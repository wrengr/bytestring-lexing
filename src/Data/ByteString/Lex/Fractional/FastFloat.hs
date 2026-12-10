{-# OPTIONS_GHC -Wall -fwarn-tabs #-}
{-# LANGUAGE BangPatterns, CPP, MagicHash, UnboxedTuples #-}
----------------------------------------------------------------
-- |
-- Module      :  Data.ByteString.Lex.Fractional.FastFloat
-- Copyright   :  Copyright (c) 2026 wren gayle romano
-- License     :  BSD-3-Clause
--
-- Fast, bit-exact IEEE 754 round-to-nearest-even parsers for
-- 'Double' (binary64) and 'Float' (binary32), combining:
--
--   1. Single-pass unboxed pointer scanning ("Data.ByteString.Lex.Fractional.Lexer").
--   2. Clinger (1990) hardware FP fast path for short exact inputs.
--   3. Eisel-Lemire (2020) + Mushtak-Lemire (2022) 128-bit fast path
--      ("Data.ByteString.Lex.Fractional.Pow5").
--   4. Exact 'Integer' fallback ("Data.ByteString.Lex.Fractional.Exact")
--      for >19-digit truncated boundary inputs.
----------------------------------------------------------------
module Data.ByteString.Lex.Fractional.FastFloat
    ( readDecimalDouble
    , readExponentialDouble
    , readDecimalFloat
    , readExponentialFloat
    ) where

#include "MachDeps.h"

import           Data.Bits              (Bits(..), countLeadingZeros)
import           Data.ByteString        (ByteString)
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Unsafe as BSU
import           Data.Word              (Word32, Word64)
#ifdef WORDS_BIGENDIAN
import           Data.Word              (byteSwap64)
#endif
import           GHC.Exts
import           GHC.Word               (Word64(..))
import           System.IO.Unsafe       (unsafeDupablePerformIO)

#if MIN_VERSION_base(4,11,0)
import           GHC.Float              (castWord64ToDouble, castWord32ToFloat)
#else
import           Foreign.Marshal.Alloc  (alloca)
import           Foreign.Ptr            (castPtr)
import           Foreign.Storable       (peek, poke)
#endif

import           Data.ByteString.Lex.Fractional.Exact
import           Data.ByteString.Lex.Fractional.Lexer
import           Data.ByteString.Lex.Fractional.Pow5

----------------------------------------------------------------
-- Public entry points

readDecimalDouble :: ByteString -> Maybe (Double, ByteString)
readDecimalDouble = readDoubleWith False

readExponentialDouble :: ByteString -> Maybe (Double, ByteString)
readExponentialDouble = readDoubleWith True

readDecimalFloat :: ByteString -> Maybe (Float, ByteString)
readDecimalFloat = readFloatWith False

readExponentialFloat :: ByteString -> Maybe (Float, ByteString)
readExponentialFloat = readFloatWith True

----------------------------------------------------------------
-- IEEE 754 constants

doubleMaxExactMantissa :: Word64
doubleMaxExactMantissa = 9007199254740991   -- 2^53 - 1

doubleInfBits, doubleImplicitBit, doubleCarryBit, doubleMantissaMask :: Word64
doubleInfBits      = 0x7FF0000000000000     -- +Infinity
doubleImplicitBit  = 0x0010000000000000     -- 2^52
doubleCarryBit     = 0x0020000000000000     -- 2^53
doubleMantissaMask = 0x000FFFFFFFFFFFFF     -- 2^52 - 1

floatMaxExactMantissa :: Word64
floatMaxExactMantissa = 16777215            -- 2^24 - 1

floatInfBits, floatMantissaMask :: Word32
floatInfBits      = 0x7F800000              -- +Infinity
floatMantissaMask = 0x007FFFFF              -- 2^23 - 1

floatImplicitBit, floatCarryBit :: Word64
floatImplicitBit = 0x00800000               -- 2^23
floatCarryBit    = 0x01000000               -- 2^24

-- | Fixed-point @log2(10) * 2^16@; exact for all @q in [-342, 308]@.
log2TenScaled :: Int
log2TenScaled = 152170 + 65536

----------------------------------------------------------------
-- Top-level 4-stage orchestration

remainderSlice :: Int# -> Int# -> ByteString -> ByteString
{-# INLINE remainderSlice #-}
remainderSlice consumed# len# bs
    | isTrue# (consumed# ==# len#) = BS.empty
    | otherwise                    = BSU.unsafeDrop (I# consumed#) bs

readDoubleWith :: Bool -> ByteString -> Maybe (Double, ByteString)
{-# INLINE readDoubleWith #-}
readDoubleWith !allowExp bs = unsafeDupablePerformIO $
    BSU.unsafeUseAsCStringLen bs $ \(Ptr addr#, I# len#) ->
        case scanNumber allowExp addr# len# of
            (# 0#, _, _, _ #) -> return Nothing
            (# n#, mant, exp10, tr# #) ->
                let !val  = convertDouble allowExp addr# n# mant exp10 (isTrue# (tr# /=# 0#))
                    !rest = remainderSlice n# len# bs
                in return $! Just $! (val, rest)

convertDouble :: Bool -> Addr# -> Int# -> Word64 -> Int -> Bool -> Double
{-# INLINE convertDouble #-}
convertDouble !allowExp addr# n# !mant !exp10 !truncated
    | mant == 0              = 0.0
    | isClingerDouble        = clingerDouble mant exp10
    | not truncated          = castWord64ToDouble (eiselLemireDoubleBits mant exp10)
    | otherwise              = bracketDouble allowExp addr# n# mant exp10
  where
    !isClingerDouble = not truncated && mant <= doubleMaxExactMantissa && exp10 >= -22 && exp10 <= 22

bracketDouble :: Bool -> Addr# -> Int# -> Word64 -> Int -> Double
{-# INLINE bracketDouble #-}
bracketDouble !allowExp addr# n# !mant !exp10
    | loBits == hiBits = castWord64ToDouble loBits
    | otherwise        = let !(exactM, exactQ) = scanExactInteger allowExp doubleMaxExactDigits addr# n#
                         in castWord64ToDouble (exactDoubleBits exactM exactQ)
  where
    !loBits = eiselLemireDoubleBits mant exp10
    !hiBits = eiselLemireDoubleBits (mant + 1) exp10

readFloatWith :: Bool -> ByteString -> Maybe (Float, ByteString)
{-# INLINE readFloatWith #-}
readFloatWith !allowExp bs = unsafeDupablePerformIO $
    BSU.unsafeUseAsCStringLen bs $ \(Ptr addr#, I# len#) ->
        case scanNumber allowExp addr# len# of
            (# 0#, _, _, _ #) -> return Nothing
            (# n#, mant, exp10, tr# #) ->
                let !val  = convertFloat allowExp addr# n# mant exp10 (isTrue# (tr# /=# 0#))
                    !rest = remainderSlice n# len# bs
                in return $! Just $! (val, rest)

convertFloat :: Bool -> Addr# -> Int# -> Word64 -> Int -> Bool -> Float
{-# INLINE convertFloat #-}
convertFloat !allowExp addr# n# !mant !exp10 !truncated
    | mant == 0       = 0.0
    | isClingerFloat  = clingerFloat mant exp10
    | not truncated   = castWord32ToFloat (eiselLemireFloatBits mant exp10)
    | otherwise       = bracketFloat allowExp addr# n# mant exp10
  where
    !isClingerFloat = not truncated && mant <= floatMaxExactMantissa && exp10 >= -10 && exp10 <= 10

bracketFloat :: Bool -> Addr# -> Int# -> Word64 -> Int -> Float
{-# INLINE bracketFloat #-}
bracketFloat !allowExp addr# n# !mant !exp10
    | loBits == hiBits = castWord32ToFloat loBits
    | otherwise        = let !(exactM, exactQ) = scanExactInteger allowExp floatMaxExactDigits addr# n#
                         in castWord32ToFloat (exactFloatBits exactM exactQ)
  where
    !loBits = eiselLemireFloatBits mant exp10
    !hiBits = eiselLemireFloatBits (mant + 1) exp10

----------------------------------------------------------------
-- Stage 2: Clinger (1990) hardware FP fast path

clingerDouble :: Word64 -> Int -> Double
{-# INLINE clingerDouble #-}
clingerDouble !mant !exp10
    | exp10 == 0 = fromIntegral mant
    | exp10 > 0  = fromIntegral mant * pow10Double exp10
    | otherwise  = fromIntegral mant / pow10Double (negate exp10)

clingerFloat :: Word64 -> Int -> Float
{-# INLINE clingerFloat #-}
clingerFloat !mant !exp10
    | exp10 == 0 = fromIntegral mant
    | exp10 > 0  = fromIntegral mant * pow10Float exp10
    | otherwise  = fromIntegral mant / pow10Float (negate exp10)

pow10Double :: Int -> Double
{-# INLINE pow10Double #-}
pow10Double e = case e of
    0  -> 1e0;  1  -> 1e1;  2  -> 1e2;  3  -> 1e3;  4  -> 1e4
    5  -> 1e5;  6  -> 1e6;  7  -> 1e7;  8  -> 1e8;  9  -> 1e9
    10 -> 1e10; 11 -> 1e11; 12 -> 1e12; 13 -> 1e13; 14 -> 1e14
    15 -> 1e15; 16 -> 1e16; 17 -> 1e17; 18 -> 1e18; 19 -> 1e19
    20 -> 1e20; 21 -> 1e21; _  -> 1e22

pow10Float :: Int -> Float
{-# INLINE pow10Float #-}
pow10Float e = case e of
    0 -> 1e0; 1 -> 1e1; 2 -> 1e2; 3 -> 1e3; 4 -> 1e4
    5 -> 1e5; 6 -> 1e6; 7 -> 1e7; 8 -> 1e8; 9 -> 1e9
    _ -> 1e10

----------------------------------------------------------------
-- Stage 3: Eisel-Lemire (2020) + Mushtak-Lemire (2022)

lookupPow5Host :: Int -> (# Word64, Word64 #)
{-# INLINE lookupPow5Host #-}
lookupPow5Host !q =
    let !(# hi0, lo0 #) = lookupPow5LE q
#ifdef WORDS_BIGENDIAN
    in (# byteSwap64 hi0, byteSwap64 lo0 #)
#else
    in (# hi0, lo0 #)
#endif

-- | Compute 128-bit @wNorm * pow5(q)@ with lazy 192-bit refinement.
computeProduct :: Word64 -> Int -> Word64 -> Int -> (# Word64, Word64 #)
{-# INLINE computeProduct #-}
computeProduct !wNorm !q !carryMask !tieMinQ =
    let !(# hi, lo #)         = lookupPow5Host q
        !(# upper0, lower0 #) = mul64x64 wNorm hi
    in if (upper0 .&. carryMask) == carryMask || (lower0 <= 1 && q >= tieMinQ && q < 0)
       then let !(# upper2, _ #) = mul64x64 wNorm lo
                !lowerSum = lower0 + upper2
                !upper1   = if lowerSum < lower0 then upper0 + 1 else upper0
            in (# upper1, lowerSum #)
       else (# upper0, lower0 #)

-- | Apply round-to-nearest-even to a shifted significand with round bit in bit 0.
roundEvenMantissa :: Word64 -> Word64 -> Int -> Int -> Int -> Int -> Word64
{-# INLINE roundEvenMantissa #-}
roundEvenMantissa !upper !lower !shiftAmt !q !tieMinQ !tieMaxQ =
    let !mant0   = upper `unsafeShiftR` shiftAmt
        !remMask = (1 `unsafeShiftL` shiftAmt) - 1
        !exactEvenTie = (mant0 .&. 3) == 1 && (upper .&. remMask) == 0
                        && lower <= 1 && q >= tieMinQ && q <= tieMaxQ
    in if exactEvenTie
       then mant0 `unsafeShiftR` 1
       else (mant0 + (mant0 .&. 1)) `unsafeShiftR` 1

-- | Convert @w * 10^q@ (@w > 0@) to IEEE 754 binary64 bits.
eiselLemireDoubleBits :: Word64 -> Int -> Word64
{-# INLINE eiselLemireDoubleBits #-}
eiselLemireDoubleBits !w !q
    | q < pow5MinExp = 0
    | q > pow5MaxExp = doubleInfBits
    | otherwise =
        let !lz       = countLeadingZeros w
            !wNorm    = w `unsafeShiftL` lz
            !(# upper, lower #) = computeProduct wNorm q 0x1FF (-4)
            !upperBit = fromIntegral (upper `unsafeShiftR` 63) :: Int
            !p2       = ((log2TenScaled * q) `unsafeShiftR` 16) + 63 - lz + upperBit + 1023
        in roundDouble upper lower p2 upperBit q

roundDouble :: Word64 -> Word64 -> Int -> Int -> Int -> Word64
{-# INLINE roundDouble #-}
roundDouble !upper !lower !p2 !upperBit !q
    | p2 < -53  = 0
    | p2 <= 0   = roundSubnormalDouble upper (upperBit + 9 + (1 - p2))
    | otherwise = roundNormalDouble upper lower p2 (upperBit + 9) q

roundSubnormalDouble :: Word64 -> Int -> Word64
{-# INLINE roundSubnormalDouble #-}
roundSubnormalDouble !upper !subShift
    | subShift >= 64           = 0
    | sub1 >= doubleImplicitBit = doubleImplicitBit
    | otherwise                = sub1
  where
    sub0 = upper `unsafeShiftR` subShift
    sub1 = (sub0 + (sub0 .&. 1)) `unsafeShiftR` 1

roundNormalDouble :: Word64 -> Word64 -> Int -> Int -> Int -> Word64
{-# INLINE roundNormalDouble #-}
roundNormalDouble !upper !lower !p2 !shiftAmt !q
    | p2' >= 2047 = doubleInfBits
    | otherwise   = (fromIntegral p2' `unsafeShiftL` 52) .|. (mant' .&. doubleMantissaMask)
  where
    !mant1 = roundEvenMantissa upper lower shiftAmt q (-4) 23
    !(# p2', mant' #)
        | mant1 >= doubleCarryBit = (# p2 + 1, mant1 `unsafeShiftR` 1 #)
        | otherwise               = (# p2, mant1 #)

-- | Convert @w * 10^q@ (@w > 0@) to IEEE 754 binary32 bits.
eiselLemireFloatBits :: Word64 -> Int -> Word32
{-# INLINE eiselLemireFloatBits #-}
eiselLemireFloatBits !w !q
    | q < -65   = 0
    | q > 39    = floatInfBits
    | otherwise =
        let !lz       = countLeadingZeros w
            !wNorm    = w `unsafeShiftL` lz
            !(# upper, lower #) = computeProduct wNorm q 0x3FFFFFFFFF (-17)
            !upperBit = fromIntegral (upper `unsafeShiftR` 63) :: Int
            !p2       = ((log2TenScaled * q) `unsafeShiftR` 16) + 63 - lz + upperBit + 127
        in roundFloat upper lower p2 upperBit q

roundFloat :: Word64 -> Word64 -> Int -> Int -> Int -> Word32
{-# INLINE roundFloat #-}
roundFloat !upper !lower !p2 !upperBit !q
    | p2 < -24  = 0
    | p2 <= 0   = roundSubnormalFloat upper (upperBit + 38 + (1 - p2))
    | otherwise = roundNormalFloat upper lower p2 (upperBit + 38) q

roundSubnormalFloat :: Word64 -> Int -> Word32
{-# INLINE roundSubnormalFloat #-}
roundSubnormalFloat !upper !subShift
    | subShift >= 64          = 0
    | sub1 >= floatImplicitBit = fromIntegral floatImplicitBit
    | otherwise               = fromIntegral sub1
  where
    sub0 = upper `unsafeShiftR` subShift
    sub1 = (sub0 + (sub0 .&. 1)) `unsafeShiftR` 1

roundNormalFloat :: Word64 -> Word64 -> Int -> Int -> Int -> Word32
{-# INLINE roundNormalFloat #-}
roundNormalFloat !upper !lower !p2 !shiftAmt !q
    | p2' >= 255 = floatInfBits
    | otherwise  = (fromIntegral p2' `unsafeShiftL` 23) .|. (fromIntegral mant' .&. floatMantissaMask)
  where
    !mant1 = roundEvenMantissa upper lower shiftAmt q (-17) 10
    !(# p2', mant' #)
        | mant1 >= floatCarryBit = (# p2 + 1, mant1 `unsafeShiftR` 1 #)
        | otherwise              = (# p2, mant1 #)

----------------------------------------------------------------
-- Low-level primitives & GHC compatibility shims

#if !MIN_VERSION_base(4,11,0)
castWord64ToDouble :: Word64 -> Double
{-# INLINE castWord64ToDouble #-}
castWord64ToDouble w = unsafeDupablePerformIO $ alloca $ \p -> poke p w >> peek (castPtr p)

castWord32ToFloat :: Word32 -> Float
{-# INLINE castWord32ToFloat #-}
castWord32ToFloat w = unsafeDupablePerformIO $ alloca $ \p -> poke p w >> peek (castPtr p)
#endif

-- | Full 64x64 -> 128-bit unsigned multiplication returning @(# hi, lo #)@.
mul64x64 :: Word64 -> Word64 -> (# Word64, Word64 #)
{-# INLINE mul64x64 #-}
#if WORD_SIZE_IN_BITS == 64
#if MIN_VERSION_base(4,16,0)
mul64x64 (W64# a#) (W64# b#) =
    case timesWord2# (word64ToWord# a#) (word64ToWord# b#) of
        (# hi#, lo# #) -> (# W64# (wordToWord64# hi#), W64# (wordToWord64# lo#) #)
#else
mul64x64 (W64# a#) (W64# b#) =
    case timesWord2# a# b# of
        (# hi#, lo# #) -> (# W64# hi#, W64# lo# #)
#endif
#else
mul64x64 a b =
    let !aLo = a .&. 0xFFFFFFFF; !aHi = a `unsafeShiftR` 32
        !bLo = b .&. 0xFFFFFFFF; !bHi = b `unsafeShiftR` 32
        !p0 = aLo * bLo; !p1 = aLo * bHi; !p2 = aHi * bLo; !p3 = aHi * bHi
        !mid = (p0 `unsafeShiftR` 32) + (p1 .&. 0xFFFFFFFF) + (p2 .&. 0xFFFFFFFF)
        !lo  = (p0 .&. 0xFFFFFFFF) .|. (mid `unsafeShiftL` 32)
        !hi  = p3 + (p1 `unsafeShiftR` 32) + (p2 `unsafeShiftR` 32) + (mid `unsafeShiftR` 32)
    in (# hi, lo #)
#endif
