{-# OPTIONS_GHC -Wall -fwarn-tabs #-}
{-# LANGUAGE BangPatterns #-}
----------------------------------------------------------------
-- |
-- Module      :  Data.ByteString.Lex.Fractional.Exact
-- Copyright   :  Copyright (c) 2026 wren gayle romano
-- License     :  BSD-3-Clause
--
-- Stage 4 exact arbitrary-precision fallback for decimal-to-IEEE-754
-- conversion. Invoked only when an input has more than 19 significant
-- digits and sits on a rounding boundary that the 128-bit fast path
-- cannot disambiguate.
--
-- Uses direct 'Integer' bit-shifts and a single 'quotRem' (avoiding
-- 'Data.Ratio' and its 'gcd' overhead).
----------------------------------------------------------------
module Data.ByteString.Lex.Fractional.Exact
    ( exactDoubleBits
    , exactFloatBits
    , doubleMaxExactDigits
    , floatMaxExactDigits
    ) where

import Data.Bits (Bits(..), countLeadingZeros)
import Data.Word (Word32, Word64)

-- | IEEE 754 binary floating-point format parameters.
data IEEEFormat = IEEEFormat
    { fmtPrecision       :: !Int -- ^ Significand bits including implicit leading bit (53 or 24)
    , fmtBias            :: !Int -- ^ Exponent bias (1023 or 127)
    , fmtMaxBiasedExp    :: !Int -- ^ Biased exponent representing Infinity (2047 or 255)
    , fmtMinSubnormalExp :: !Int -- ^ Binary exponent of LSB of smallest subnormal (-1074 or -149)
    }

binary64, binary32 :: IEEEFormat
binary64 = IEEEFormat 53 1023 2047 (-1074)
binary32 = IEEEFormat 24  127  255  (-149)

-- | Maximum significant decimal digits needed for exact IEEE 754 rounding.
doubleMaxExactDigits, floatMaxExactDigits :: Int
doubleMaxExactDigits = 768
floatMaxExactDigits  = 112

-- | Exact IEEE 754 binary64 bit pattern for @m * 10^q@ (@m >= 0@).
exactDoubleBits :: Integer -> Int -> Word64
exactDoubleBits = exactDecimalToIEEE binary64

-- | Exact IEEE 754 binary32 bit pattern for @m * 10^q@ (@m >= 0@).
exactFloatBits :: Integer -> Int -> Word32
exactFloatBits m q = fromIntegral (exactDecimalToIEEE binary32 m q)

-- | Exact IEEE 754 round-to-nearest-even conversion of @m * 10^q@ (@m >= 0@).
exactDecimalToIEEE :: IEEEFormat -> Integer -> Int -> Word64
exactDecimalToIEEE fmt !m !q
    | m <= 0    = 0
    | otherwise = packIEEEBits fmt kOut sigOut
  where
    !(num, den)               = toUnreducedFraction m q
    !k0                       = initialShift fmt num den q
    !(kAligned, sig0, r0, d0) = alignSignificand fmt num den q k0
    !sig1                     = roundHalfToEven sig0 r0 d0
    !(kOut, sigOut)           = carrySignificand fmt kAligned sig1

-- | Express @m * 10^q@ as @(num / den) * 2^q@ without computing @gcd@.
toUnreducedFraction :: Integer -> Int -> (Integer, Integer)
toUnreducedFraction !m !q
    | q >= 0    = (m * (5 ^ q), 1)
    | otherwise = (m, 5 ^ negate q)

-- | Initial binary shift estimate @k0 = max (floor(log2(value)) - (prec - 1)) minSubExp@.
initialShift :: IEEEFormat -> Integer -> Integer -> Int -> Int
initialShift fmt !num !den !q =
    let !e0 = q + integerBitLength num - integerBitLength den
    in max (e0 - (fmtPrecision fmt - 1)) (fmtMinSubnormalExp fmt)

-- | Compute @(sig, rem, den')@ such that @(num / den) * 2^(q - k) = sig + rem / den'@.
divideAtShift :: Integer -> Integer -> Int -> Int -> (Integer, Integer, Integer)
divideAtShift !num !den !q !k
    | s >= 0    = let !(sig, r) = (num `unsafeShiftL` s) `quotRem` den in (sig, r, den)
    | otherwise = let !den'     = den `unsafeShiftL` negate s
                      !(sig, r) = num `quotRem` den'
                  in (sig, r, den')
  where
    !s = q - k

-- | Adjust shift @k@ by at most 1 so @sig@ has the exact target significand width.
alignSignificand :: IEEEFormat -> Integer -> Integer -> Int -> Int -> (Int, Integer, Integer, Integer)
alignSignificand fmt !num !den !q !k
    | sig >= maxSig                        = alignSignificand fmt num den q (k + 1)
    | sig < minNormalSig && k > minSubExp  = alignSignificand fmt num den q (k - 1)
    | otherwise                            = (k, sig, r, d)
  where
    !(sig, r, d)  = divideAtShift num den q k
    !minNormalSig = (1 :: Integer) `unsafeShiftL` (fmtPrecision fmt - 1)
    !maxSig       = (1 :: Integer) `unsafeShiftL` fmtPrecision fmt
    !minSubExp    = fmtMinSubnormalExp fmt

-- | Round-to-nearest-even using the exact remainder @r / d@.
roundHalfToEven :: Integer -> Integer -> Integer -> Integer
roundHalfToEven !sig !r !d = case compare (r `unsafeShiftL` 1) d of
    LT -> sig
    GT -> sig + 1
    EQ -> if odd sig then sig + 1 else sig

-- | Normalize a rounding carry out of the significand.
carrySignificand :: IEEEFormat -> Int -> Integer -> (Int, Integer)
carrySignificand fmt !k !sig
    | sig >= maxSig = (k + 1, sig `unsafeShiftR` 1)
    | otherwise     = (k, sig)
  where
    !maxSig = (1 :: Integer) `unsafeShiftL` fmtPrecision fmt

-- | Pack binary shift @k@ and rounded significand @sig@ into IEEE 754 bits.
packIEEEBits :: IEEEFormat -> Int -> Integer -> Word64
packIEEEBits fmt !k !sig
    | sig < minNormalSig     = fromInteger sig
    | biasedExp >= maxBiased = fromIntegral maxBiased `unsafeShiftL` fracBits
    | otherwise              = (fromIntegral biasedExp `unsafeShiftL` fracBits) .|. (fromInteger sig .&. mantMask)
  where
    !fracBits     = fmtPrecision fmt - 1
    !minNormalSig = (1 :: Integer) `unsafeShiftL` fracBits
    !mantMask     = (1 `unsafeShiftL` fracBits) - 1
    !biasedExp    = k + fracBits + fmtBias fmt
    !maxBiased    = fmtMaxBiasedExp fmt

-- | Bit length of a positive 'Integer' (@floor(log2 n) + 1@).
integerBitLength :: Integer -> Int
integerBitLength = go 0
  where
    go !acc !n
        | n == 0                   = acc
        | n >= 0x10000000000000000 = go (acc + 64) (n `unsafeShiftR` 64)
        | otherwise                = acc + (64 - countLeadingZeros (fromInteger n :: Word64))
