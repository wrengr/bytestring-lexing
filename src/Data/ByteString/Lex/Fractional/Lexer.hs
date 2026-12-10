{-# OPTIONS_GHC -Wall -fwarn-tabs #-}
{-# LANGUAGE BangPatterns, MagicHash, UnboxedTuples #-}
----------------------------------------------------------------
-- |
-- Module      :  Data.ByteString.Lex.Fractional.Lexer
-- Copyright   :  Copyright (c) 2026 wren gayle romano
-- License     :  BSD-3-Clause
--
-- Single-pass ASCII decimal and exponential scanners operating
-- directly on raw byte pointers without intermediate allocations.
----------------------------------------------------------------
module Data.ByteString.Lex.Fractional.Lexer
    ( scanNumber
    , scanExactInteger
    ) where

import Data.Word (Word8, Word64)
import GHC.Exts
import GHC.Word  (Word8(..))

----------------------------------------------------------------
-- ASCII byte constants & small helpers

asciiZero, asciiDot, asciiPlus, asciiMinus, asciiLowerE, asciiUpperE :: Word8
asciiZero   = 0x30 -- '0'
asciiDot    = 0x2E -- '.'
asciiPlus   = 0x2B -- '+'
asciiMinus  = 0x2D -- '-'
asciiLowerE = 0x65 -- 'e'
asciiUpperE = 0x45 -- 'E'

expClampBound :: Int
expClampBound = 10000000

peekByte :: Addr# -> Int# -> Word8
{-# INLINE peekByte #-}
peekByte addr# i# = W8# (indexWord8OffAddr# addr# i#)

isDigitByte :: Word8 -> Bool
{-# INLINE isDigitByte #-}
isDigitByte w = w - asciiZero <= 9

isExpMarker :: Word8 -> Bool
{-# INLINE isExpMarker #-}
isExpMarker c = c == asciiLowerE || c == asciiUpperE

hasFractionalPart :: Addr# -> Int# -> Int# -> Bool
{-# INLINE hasFractionalPart #-}
hasFractionalPart addr# len# i# =
    isTrue# ((i# +# 1#) <# len#)
    && peekByte addr# i# == asciiDot
    && isDigitByte (peekByte addr# (i# +# 1#))

word8ToInt# :: Word8 -> Int#
{-# INLINE word8ToInt# #-}
word8ToInt# w = case fromIntegral w :: Int of I# i# -> i#

clampInc# :: Int# -> Int#
{-# INLINE clampInc# #-}
clampInc# e# = if isTrue# (e# <# 10000000#) then e# +# 1# else e#

clampDec# :: Int# -> Int#
{-# INLINE clampDec# #-}
clampDec# e# = if isTrue# (e# ># -10000000#) then e# -# 1# else e#

----------------------------------------------------------------
-- Stage 1: Fast unboxed scanner into (Word64, Int)

-- | Scan an unsigned decimal (@allowExp = False@) or exponential
-- (@allowExp = True@) number starting at @addr#@ of length @len#@.
--
-- Returns @(# consumed, mantissa, exp10, truncated #)@.
scanNumber :: Bool -> Addr# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanNumber #-}
scanNumber !allowExp addr# len#
    | isTrue# (len# <=# 0#) || not (isDigitByte (peekByte addr# 0#)) = (# 0#, 0, 0, 0# #)
    | otherwise = skipLeadZeros allowExp addr# len# 0#

skipLeadZeros :: Bool -> Addr# -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE skipLeadZeros #-}
skipLeadZeros !allowExp addr# len# i#
    | isTrue# (i# <# len#) && peekByte addr# i# == asciiZero =
        skipLeadZeros allowExp addr# len# (i# +# 1#)
    | otherwise =
        scanIntDigits allowExp addr# len# i# 0 0# 0# 0#

scanIntDigits :: Bool -> Addr# -> Int# -> Int# -> Word64 -> Int# -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanIntDigits #-}
scanIntDigits !allowExp addr# len# i# !mant !ndig !exp10 !trunc
    | isTrue# (i# <# len#) && d <= 9 =
        if isTrue# (ndig <# 19#)
        then scanIntDigits allowExp addr# len# (i# +# 1#) (mant * 10 + fromIntegral d) (ndig +# 1#) exp10 trunc
        else scanIntDigits allowExp addr# len# (i# +# 1#) mant ndig (clampInc# exp10) (if d /= 0 then 1# else trunc)
    | otherwise =
        scanDot allowExp addr# len# i# mant ndig exp10 trunc
  where
    d = peekByte addr# i# - asciiZero

scanDot :: Bool -> Addr# -> Int# -> Int# -> Word64 -> Int# -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanDot #-}
scanDot !allowExp addr# len# i# !mant !ndig !exp10 !trunc
    | not (hasFractionalPart addr# len# i#) = scanExponent allowExp addr# len# i# mant exp10 trunc
    | isTrue# (ndig ==# 0#)                 = skipFracZeros allowExp addr# len# (i# +# 1#) exp10
    | otherwise                             = scanFracDigits allowExp addr# len# (i# +# 1#) mant ndig exp10 trunc

skipFracZeros :: Bool -> Addr# -> Int# -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE skipFracZeros #-}
skipFracZeros !allowExp addr# len# i# !exp10
    | isTrue# (i# <# len#) && peekByte addr# i# == asciiZero =
        skipFracZeros allowExp addr# len# (i# +# 1#) (clampDec# exp10)
    | otherwise =
        scanFracDigits allowExp addr# len# i# 0 0# exp10 0#

scanFracDigits :: Bool -> Addr# -> Int# -> Int# -> Word64 -> Int# -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanFracDigits #-}
scanFracDigits !allowExp addr# len# i# !mant !ndig !exp10 !trunc
    | isTrue# (i# <# len#) && d <= 9 =
        if isTrue# (ndig <# 19#)
        then scanFracDigits allowExp addr# len# (i# +# 1#) (mant * 10 + fromIntegral d) (ndig +# 1#) (exp10 -# 1#) trunc
        else scanFracDigits allowExp addr# len# (i# +# 1#) mant ndig exp10 (if d /= 0 then 1# else trunc)
    | otherwise =
        scanExponent allowExp addr# len# i# mant exp10 trunc
  where
    d = peekByte addr# i# - asciiZero

scanExponent :: Bool -> Addr# -> Int# -> Int# -> Word64 -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanExponent #-}
scanExponent !allowExp addr# len# i# !mant !exp10 !trunc
    | allowExp && isTrue# (i# <# len#) && isExpMarker (peekByte addr# i#) =
        scanExpSign addr# len# i# (i# +# 1#) mant exp10 trunc
    | otherwise =
        (# i#, mant, I# exp10, trunc #)

scanExpSign :: Addr# -> Int# -> Int# -> Int# -> Word64 -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanExpSign #-}
scanExpSign addr# len# eStart# j# !mant !exp10 !trunc
    | isTrue# (j# >=# len#) = (# eStart#, mant, I# exp10, trunc #)
    | c == asciiMinus       = scanExpFirst addr# len# eStart# (j# +# 1#) True  mant exp10 trunc
    | c == asciiPlus        = scanExpFirst addr# len# eStart# (j# +# 1#) False mant exp10 trunc
    | otherwise             = scanExpFirst addr# len# eStart# j#         False mant exp10 trunc
  where
    c = peekByte addr# j#

scanExpFirst :: Addr# -> Int# -> Int# -> Int# -> Bool -> Word64 -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanExpFirst #-}
scanExpFirst addr# len# eStart# j# !neg !mant !exp10 !trunc
    | isTrue# (j# <# len#) && d <= 9 =
        scanExpDigits addr# len# (j# +# 1#) (word8ToInt# d) neg mant exp10 trunc
    | otherwise =
        (# eStart#, mant, I# exp10, trunc #)
  where
    d = peekByte addr# j# - asciiZero

scanExpDigits :: Addr# -> Int# -> Int# -> Int# -> Bool -> Word64 -> Int# -> Int# -> (# Int#, Word64, Int, Int# #)
{-# INLINE scanExpDigits #-}
scanExpDigits addr# len# j# !acc !neg !mant !exp10 !trunc
    | isTrue# (j# <# len#) && d <= 9 =
        let !acc' = if isTrue# (acc <# 10000000#) then (acc *# 10#) +# word8ToInt# d else acc
        in scanExpDigits addr# len# (j# +# 1#) acc' neg mant exp10 trunc
    | otherwise =
        (# j#, mant, I# (if neg then exp10 -# acc else exp10 +# acc), trunc #)
  where
    d = peekByte addr# j# - asciiZero

----------------------------------------------------------------
-- Exact scanner for Stage 4 fallback (>19-digit boundary inputs)

-- | Re-scan an already-validated @[addr#, addr# + len#)@ slice into an exact
-- @(mantissa :: Integer, exp10 :: Int)@ pair, capping significant digits at
-- @maxDigits@ and collapsing any non-zero trailing digits into a sticky @1@.
scanExactInteger :: Bool -> Int -> Addr# -> Int# -> (Integer, Int)
scanExactInteger !allowExp !maxDig addr# len# =
    exactSkipLead allowExp maxDig addr# len# 0#

exactSkipLead :: Bool -> Int -> Addr# -> Int# -> Int# -> (Integer, Int)
exactSkipLead !allowExp !maxDig addr# len# i#
    | isTrue# (i# <# len#) && peekByte addr# i# == asciiZero =
        exactSkipLead allowExp maxDig addr# len# (i# +# 1#)
    | otherwise =
        exactIntDigits allowExp maxDig addr# len# i# 0 0 0 False

exactIntDigits :: Bool -> Int -> Addr# -> Int# -> Int# -> Integer -> Int -> Int -> Bool -> (Integer, Int)
exactIntDigits !allowExp !maxDig addr# len# i# !acc !ndig !exp10 !sticky
    | isTrue# (i# <# len#) && d <= 9 =
        if ndig < maxDig
        then exactIntDigits allowExp maxDig addr# len# (i# +# 1#) (acc * 10 + fromIntegral d) (ndig + 1) exp10 sticky
        else exactIntDigits allowExp maxDig addr# len# (i# +# 1#) acc ndig (exp10 + 1) (sticky || d /= 0)
    | otherwise =
        exactDot allowExp maxDig addr# len# i# acc ndig exp10 sticky
  where
    d = peekByte addr# i# - asciiZero

exactDot :: Bool -> Int -> Addr# -> Int# -> Int# -> Integer -> Int -> Int -> Bool -> (Integer, Int)
exactDot !allowExp !maxDig addr# len# i# !acc !ndig !exp10 !sticky
    | not (hasFractionalPart addr# len# i#) = exactFinish allowExp addr# len# i# acc exp10 sticky
    | ndig == 0                             = exactSkipFracZeros allowExp maxDig addr# len# (i# +# 1#) exp10
    | otherwise                             = exactFracDigits allowExp maxDig addr# len# (i# +# 1#) acc ndig exp10 sticky

exactSkipFracZeros :: Bool -> Int -> Addr# -> Int# -> Int# -> Int -> (Integer, Int)
exactSkipFracZeros !allowExp !maxDig addr# len# i# !exp10
    | isTrue# (i# <# len#) && peekByte addr# i# == asciiZero =
        exactSkipFracZeros allowExp maxDig addr# len# (i# +# 1#) (exp10 - 1)
    | otherwise =
        exactFracDigits allowExp maxDig addr# len# i# 0 0 exp10 False

exactFracDigits :: Bool -> Int -> Addr# -> Int# -> Int# -> Integer -> Int -> Int -> Bool -> (Integer, Int)
exactFracDigits !allowExp !maxDig addr# len# i# !acc !ndig !exp10 !sticky
    | isTrue# (i# <# len#) && d <= 9 =
        if ndig < maxDig
        then exactFracDigits allowExp maxDig addr# len# (i# +# 1#) (acc * 10 + fromIntegral d) (ndig + 1) (exp10 - 1) sticky
        else exactFracDigits allowExp maxDig addr# len# (i# +# 1#) acc ndig exp10 (sticky || d /= 0)
    | otherwise =
        exactFinish allowExp addr# len# i# acc exp10 sticky
  where
    d = peekByte addr# i# - asciiZero

exactFinish :: Bool -> Addr# -> Int# -> Int# -> Integer -> Int -> Bool -> (Integer, Int)
exactFinish !allowExp addr# len# i# !acc !exp10 !sticky =
    let !expFinal
            | allowExp && isTrue# (i# <# len#) && isExpMarker (peekByte addr# i#) =
                exp10 + exactSignedExp addr# len# (i# +# 1#)
            | otherwise = exp10
    in if sticky then (acc * 10 + 1, expFinal - 1) else (acc, expFinal)

exactSignedExp :: Addr# -> Int# -> Int# -> Int
exactSignedExp addr# len# j#
    | isTrue# (j# >=# len#) = 0
    | c == asciiMinus       = negate (exactExpDigits addr# len# (j# +# 1#) 0)
    | c == asciiPlus        = exactExpDigits addr# len# (j# +# 1#) 0
    | otherwise             = exactExpDigits addr# len# j# 0
  where
    c = peekByte addr# j#

exactExpDigits :: Addr# -> Int# -> Int# -> Int -> Int
exactExpDigits addr# len# j# !acc
    | isTrue# (j# <# len#) && d <= 9 =
        let !acc' = if acc < expClampBound then acc * 10 + fromIntegral d else acc
        in exactExpDigits addr# len# (j# +# 1#) acc'
    | otherwise = acc
  where
    d = peekByte addr# j# - asciiZero
