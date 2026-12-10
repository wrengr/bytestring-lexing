{-# OPTIONS_GHC -Wall -fwarn-tabs #-}
{-# LANGUAGE RankNTypes, ScopedTypeVariables #-}
----------------------------------------------------------------
--                                                    2021.10.17
-- |
-- Module      :  test/Fractional
-- Copyright   :  Copyright (c) 2015--2021 wren gayle romano
-- License     :  BSD2
-- Maintainer  :  wren@cpan.org
-- Stability   :  test framework
-- Portability :  ScopedTypeVariables + RankNTypes
--
-- Correctness testing for "Data.ByteString.Lex.Fractional".
----------------------------------------------------------------
module Fractional (main, tests) where

import qualified Test.Tasty                   as Tasty
--import qualified Test.Tasty.SmallCheck        as SC
import qualified Test.Tasty.QuickCheck        as QC
import           Data.ByteString              (ByteString)
import qualified Data.ByteString              as BS
import qualified Data.ByteString.Char8        as BS8
import           Data.ByteString.Lex.Fractional
import           Data.Ratio                   ((%))
import           Data.Word                    (Word32, Word64)
import           GHC.Float                    ( castDoubleToWord64, castWord64ToDouble
                                              , castFloatToWord32, castWord32ToFloat
                                              )
import           Numeric                      (showFFloat)

----------------------------------------------------------------
----------------------------------------------------------------
-- We reimplement Data.Proxy to avoid build errors on older systems

data Proxy a = Proxy

asProxyTypeOf :: a -> Proxy a -> a
asProxyTypeOf a _ = a

----------------------------------------------------------------
-- | Fuzzy equality checking for precision-limited floating-point numbers.
(=~=) :: (Fractional a, Ord a) => a -> a -> Bool
(=~=) a b = a == b || abs (a - b) <= max (abs a) (abs b) * 1e-5


----------------------------------------------------------------
----- QuickCheck\/SmallCheck properties
-- N.B., these properties do not hold of 'Rational', since those
-- are shown as @numerator % denominator@.


-- | Converting a non-negative number to a string using 'show' and
-- then reading it back using 'readDecimal' returns the original
-- number.
prop_readDecimal_show
    :: (Show a, Ord a, Fractional a) => Proxy a -> Integer -> Bool
prop_readDecimal_show proxy x =
    let px = abs x in
    case (readDecimal . BS8.pack . show) px of
    Nothing         -> False
    Just (py, rest) ->
        BS.null rest && py == (fromInteger px `asProxyTypeOf` proxy)


-- | Converting a number to a string using 'show' and then reading
-- it back using @'readSigned' 'readDecimal'@ returns the original
-- number.
prop_readSignedDecimal_show
    :: (Show a, Ord a, Fractional a) => Proxy a -> Integer -> Bool
prop_readSignedDecimal_show proxy x =
    case (readSigned readDecimal . BS8.pack . show) x of
    Nothing        -> False
    Just (y, rest) ->
        BS.null rest && y == (fromInteger x `asProxyTypeOf` proxy)

----------------------------------------------------------------
-- | Converting a non-negative number to a string using 'show' and
-- then reading it back using 'readExponential' returns the original
-- number.
prop_readExponential_show :: (Show a, Ord a, Fractional a) => a -> Bool
prop_readExponential_show x =
    let px = abs x in
    case (readExponential . BS8.pack . show) px of
    Nothing         -> False
    Just (py, rest) -> BS.null rest && px == py


-- | Converting a number to a string using 'show' and then reading
-- it back using @'readSigned' 'readExponential'@ returns the
-- original number.
prop_readSignedExponential_show
    :: (Show a, Ord a, Fractional a) => a -> Bool
prop_readSignedExponential_show x =
    case (readSigned readExponential . BS8.pack . show) x of
    Nothing        -> False
    Just (y, rest) -> BS.null rest && x == y

----------------------------------------------------------------

-- | Use \"infinity\" as the precision-limit for a reader.
atInfinity
    :: (Int -> ByteString -> Maybe (a,ByteString))
    -> ByteString -> Maybe (a,ByteString)
atInfinity f = (\xs -> f (1 + BS.length xs) xs)

-- | Use a 'RealFloat' type's inherent limit as the precision-limit
-- for a reader.
atInherent
    :: forall a. RealFloat a
    => (Int -> ByteString -> Maybe (a,ByteString))
    -> ByteString -> Maybe (a,ByteString)
atInherent f = f (decimalPrecision (Proxy::Proxy a))


-- BUG: at Double, fails on 5.0e-324
--
-- | Converting a non-negative number to a string using 'show' and
-- then reading it back using 'readDecimalLimited' with an \"infinite\"
-- precision limit returns the original number.
prop_readDecimalLimitedInfinity_show
    :: (Show a, Ord a, Fractional a) => Proxy a -> Integer -> Bool
prop_readDecimalLimitedInfinity_show proxy x =
    let px = abs x in
    case (atInfinity readDecimalLimited . BS8.pack . show) px of
    Nothing         -> False
    Just (py, rest) ->
        BS.null rest && py =~= (fromInteger px `asProxyTypeOf` proxy)

-- | Converting a non-negative number to a string using 'show' and
-- then reading it back using 'readExponentialLimited' with an
-- \"infinite\" precision limit returns the original number.
prop_readExponentialLimitedInfinity_show
    :: (Show a, Ord a, Fractional a) => a -> Bool
prop_readExponentialLimitedInfinity_show x =
    let px = abs x in
    case (atInfinity readExponentialLimited . BS8.pack . show) px of
    Nothing         -> False
    Just (py, rest) -> BS.null rest && px =~= py


-- | Converting a non-negative number to a string using 'show' and
-- then reading it back using 'readDecimalLimited' with the type's
-- inherent precision limit returns the original number.
prop_readDecimalLimitedInherent_show
    :: (Show a, Ord a, RealFloat a) => Proxy a -> Integer -> Bool
prop_readDecimalLimitedInherent_show proxy x =
    let px = abs x in
    case (atInherent readDecimalLimited . BS8.pack . show) px of
    Nothing         -> False
    Just (py, rest) ->
        BS.null rest && py =~= (fromInteger px `asProxyTypeOf` proxy)

-- | Converting a non-negative number to a string using 'show' and
-- then reading it back using 'readExponentialLimited' with the
-- type's inherent precision limit returns the original number.
prop_readExponentialLimitedInherent_show
    :: (Show a, Ord a, RealFloat a) => a -> Bool
prop_readExponentialLimitedInherent_show x =
    let px = abs x in
    case (atInherent readExponentialLimited . BS8.pack . show) px of
    Nothing         -> False
    Just (py, rest) -> BS.null rest && px =~= py

----------------------------------------------------------------
----------------------------------------------------------------
floatProxy :: Proxy Float
floatProxy = Proxy

doubleProxy :: Proxy Double
doubleProxy = Proxy

atFloat :: (Float -> a) -> Float -> a
atFloat = id

atDouble :: (Double -> a) -> Double -> a
atDouble = id

qc_testGroup_Proxy
    :: QC.Testable b
    => String
    -> (forall a. (RealFloat a, Ord a, Show a) => Proxy a -> b)
    -> Tasty.TestTree
qc_testGroup_Proxy n f =
    Tasty.testGroup n
        [ QC.testProperty "Float"  $ f floatProxy
        , QC.testProperty "Double" $ f doubleProxy
        ]

qc_testGroup_At
    :: QC.Testable b
    => String
    -> (forall a. (RealFloat a, Ord a, Show a) => a -> b)
    -> Tasty.TestTree
qc_testGroup_At n f =
    Tasty.testGroup n
        [ QC.testProperty "Float"  $ atFloat  f
        , QC.testProperty "Double" $ atDouble f
        ]

----------------------------------------------------------------
main :: IO ()
main = Tasty.defaultMain tests

tests :: Tasty.TestTree
tests = Tasty.testGroup "Fractional Tests"
    [ Tasty.testGroup "Properties"
        [ quickcheckTests
        , smallcheckTests
        ]
    , ieee754EdgeCaseTests
    ]

-- | Round-trip a finite 'Double' through 'show' and 'readExponential'.
roundTripDouble :: Double -> Bool
roundTripDouble x =
    case readSigned readExponential (BS8.pack (show x)) of
        Just (d, rest) -> BS.null rest && castDoubleToWord64 d == castDoubleToWord64 x
        Nothing        -> False

-- | Round-trip a finite 'Double' through fixed-point decimal 'showFFloat' and 'readDecimal'.
roundTripDecimalDouble :: Double -> Bool
roundTripDecimalDouble x =
    case readSigned readDecimal (BS8.pack (showFFloat Nothing x "")) of
        Just (d, rest) -> BS.null rest && castDoubleToWord64 d == castDoubleToWord64 x
        Nothing        -> False

-- | Round-trip a finite 'Float' through 'show' and 'readExponential'.
roundTripFloat :: Float -> Bool
roundTripFloat x =
    case readSigned readExponential (BS8.pack (show x)) of
        Just (f, rest) -> BS.null rest && castFloatToWord32 f == castFloatToWord32 x
        Nothing        -> False

-- | Round-trip arbitrary finite IEEE 754 'Double' bit patterns (covers subnormals,
-- extreme exponents, and full 17-digit significands).
prop_roundTrip_finiteDoubleBits :: Word64 -> QC.Property
prop_roundTrip_finiteDoubleBits w =
    let x = castWord64ToDouble w
    in not (isNaN x || isInfinite x) QC.==> roundTripDouble x

-- | Round-trip arbitrary finite IEEE 754 'Float' bit patterns.
prop_roundTrip_finiteFloatBits :: Word32 -> QC.Property
prop_roundTrip_finiteFloatBits w =
    let x = castWord32ToFloat w
    in not (isNaN x || isInfinite x) QC.==> roundTripFloat x

-- | Parse with 'readExponential' and assert bit-exact 'Double' equality.
checkDouble :: String -> Double -> Bool
checkDouble s expected =
    case readExponential (BS8.pack s) of
        Just (d, rest) -> BS.null rest && castDoubleToWord64 d == castDoubleToWord64 expected
        Nothing        -> False

ieee754EdgeCaseTests :: Tasty.TestTree
ieee754EdgeCaseTests = Tasty.testGroup "IEEE 754 Round-Trip & Boundary Cases"
    [ Tasty.localOption (QC.QuickCheckTests 1000) $
        QC.testProperty "arbitrary finite Double bit patterns round-trip"
            prop_roundTrip_finiteDoubleBits
    , Tasty.localOption (QC.QuickCheckTests 1000) $
        QC.testProperty "arbitrary finite Float bit patterns round-trip"
            prop_roundTrip_finiteFloatBits
    , QC.testProperty "round-trip Double values (readExponential)" $
        QC.once $ all roundTripDouble
            [ 0.0, -0.0
            , 0.22205470678050226
            , 0.22205470678050224
            , 5e-324                     -- smallest positive subnormal
            , 2.2250738585072014e-308    -- smallest positive normal
            , 1.7976931348623157e308     -- largest finite Double
            ]
    , QC.testProperty "round-trip Double values (readDecimal)" $
        QC.once $ all roundTripDecimalDouble
            [ 0.0
            , 0.22205470678050226
            , 0.22205470678050224
            , 123.456
            , 9007199254740992.0
            ]
    , QC.testProperty "round-trip Float values (readExponential)" $
        QC.once $ all roundTripFloat
            [ 0.0, -0.0, 0.1
            , 1.4e-45                    -- smallest positive subnormal
            , 3.4028235e38               -- largest finite Float
            ]
    -- Boundary cases that cannot be produced by 'show' (underflow, overflow, halfway ties)
    , QC.testProperty "Double underflow to 0.0" $
        QC.once $ checkDouble "2.4703282292062327e-324" 0.0
    , QC.testProperty "Double overflow to Infinity" $
        QC.once $ checkDouble "1.7976931348623159e308" (1 / 0)
    , QC.testProperty "Double zero with huge exponent" $
        QC.once $ checkDouble "0e999999999999" 0.0
    , QC.testProperty "Double halfway tie-to-even (2^53 + 1 -> 2^53)" $
        QC.once $ checkDouble "9007199254740993" 9007199254740992.0
    , QC.testProperty "Double halfway tie-to-even (2^53 + 3 -> 2^53 + 4)" $
        QC.once $ checkDouble "9007199254740995" 9007199254740996.0
    , QC.testProperty "Double >19-digit exact halfway tie (1 + 2^-53 -> 1.0)" $
        QC.once $ checkDouble "1.00000000000000011102230246251565404236316680908203125" 1.0
    , QC.testProperty "Double >19-digit just above halfway" $
        QC.once $ checkDouble "1.000000000000000111022302462515654042363166809082031251" (1.0 + 2.220446049250313e-16)
    , QC.testProperty "Lexing remainder: trailing dot not consumed" $
        QC.once $ (readDecimal (BS8.pack "123.abc") :: Maybe (Double, ByteString)) == Just (123.0, BS8.pack ".abc")
    , QC.testProperty "Lexing remainder: trailing e+ not consumed" $
        QC.once $ (readExponential (BS8.pack "123e+x") :: Maybe (Double, ByteString)) == Just (123.0, BS8.pack "e+x")
    , QC.testProperty "Lexing: leading dot returns Nothing" $
        QC.once $ (readDecimal (BS8.pack ".5") :: Maybe (Double, ByteString)) == Nothing
    , QC.testProperty "Rational exact parsing" $
        QC.once $ (readDecimal (BS8.pack "0.22205470678050226") :: Maybe (Rational, ByteString))
                  == Just (22205470678050226 % 100000000000000000, BS.empty)
    ]


quickcheckTests :: Tasty.TestTree
quickcheckTests = Tasty.testGroup "(checked by QuickCheck)"
    [ qc_testGroup_Proxy
        "prop_readDecimal_show"
         prop_readDecimal_show
    , qc_testGroup_Proxy
        "prop_readSignedDecimal_show"
         prop_readSignedDecimal_show
    , qc_testGroup_At
        "prop_readExponential_show"
         prop_readExponential_show
    , qc_testGroup_At
        "prop_readSignedExponential_show"
         prop_readSignedExponential_show
    , qc_testGroup_Proxy
        "prop_readDecimalLimitedInfinity_show"
         prop_readDecimalLimitedInfinity_show
    , qc_testGroup_At
        "prop_readExponentialLimitedInfinity_show"
         prop_readExponentialLimitedInfinity_show
    , qc_testGroup_Proxy
        "prop_readDecimalLimitedInherent_show"
         prop_readDecimalLimitedInherent_show
    , qc_testGroup_At
        "prop_readExponentialLimitedInherent_show"
         prop_readExponentialLimitedInherent_show
    ]


-- TODO: how to properly utilize SmallCheck for this module?
-- TODO: how can we set a default 'SmallCheckDepth' while still allowing @--smallcheck-depth@ to override that default?
smallcheckTests :: Tasty.TestTree
smallcheckTests =
    -- Tasty.localOption (SC.SmallCheckDepth (2 ^ (8 :: Int))) $
    Tasty.testGroup "(checked by SmallCheck)"
        [
        ]

----------------------------------------------------------------
----------------------------------------------------------- fin.
