-- | Tests for readers

{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-missing-signatures #-}
module Tests.Properties.Read
    ( testRead
    ) where

import Data.Bits (finiteBitSize)
import Data.Char (isDigit, isHexDigit)
import Numeric (showHex)
import Test.Tasty (TestTree, testGroup, localOption, mkTimeout)
import Test.Tasty.QuickCheck (testProperty)
import Test.QuickCheck
import Tests.QuickCheckUtils (BigInt(Big))
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Read as TL
import qualified Data.Text.Read as T

-- Reading.

t_decimal n s =
    T.signed T.decimal (T.pack (show n) `T.append` t) === Right (n,t)
    where t = T.dropWhile isDigit s
tl_decimal n s =
    TL.signed TL.decimal (TL.pack (show n) `TL.append` t) === Right (n,t)
    where t = TL.dropWhile isDigit s

t_decimal_int (n :: Int) = t_decimal n
t_decimal_integer (Big n) = t_decimal n

tl_decimal_int (n :: Int) = tl_decimal n
tl_decimal_integer (Big n) = tl_decimal n

t_hexadecimal n s ox =
    T.hexadecimal (T.concat [p, T.pack (showHex n ""), t]) === Right (n,t)
    where t = T.dropWhile isHexDigit s
          p = if ox then "0x" else ""
tl_hexadecimal n s ox =
    TL.hexadecimal (TL.concat [p, TL.pack (showHex n ""), t]) === Right (n,t)
    where t = TL.dropWhile isHexDigit s
          p = if ox then "0x" else ""

t_hexadecimal_int (Positive (n :: Int)) = t_hexadecimal n
t_hexadecimal_integer (Positive (Big n)) = t_hexadecimal n

tl_hexadecimal_int (Positive (n :: Int)) = tl_hexadecimal n
tl_hexadecimal_integer (Positive (Big n)) = tl_hexadecimal n

isFloaty c = c `elem` ("+-.0123456789eE" :: String)

t_read_rational :: Double -> T.Text -> Property
t_read_rational n s =
  case T.rational (T.pack (show n) `T.append` t) of
    Left err       -> counterexample err $ property False
    Right (n', t') -> t === t' .&&. n' === n''
  where
    t = T.dropWhile isFloaty s
    n'' = read (show n) :: Double

t_read_double :: Double -> T.Text -> Property
t_read_double n s =
  T.double (T.pack (show n) `T.append` t) === Right (n, t)
  where
    t = T.dropWhile isFloaty s

tl_read_rational :: Double -> TL.Text -> Property
tl_read_rational n s =
  case TL.rational (TL.pack (show n) `TL.append` t) of
    Left err       -> counterexample err $ property False
    Right (n', t') -> t === t' .&&. n' === n''
  where
    t = TL.dropWhile isFloaty s
    n'' = read (show n) :: Double

tl_read_double :: Double -> TL.Text -> Property
tl_read_double n s =
  TL.double (TL.pack (show n) `TL.append` t) === Right (n, t)
  where
    t = TL.dropWhile isFloaty s

double_rounding :: Property
double_rounding = once $ conjoin
  [ counterexample s $
      T.double (T.pack s `T.append` "!") === Right (n, "!") .&&.
      TL.double (TL.fromChunks (map T.singleton s) `TL.append` "!") === Right (n, "!")
  | s <- cases
  , let n = read s :: Double
  ]
  where
    cases =
      -- These two inputs used to round to the same Double.
      [ "0.22205470678050224", "0.22205470678050226"

      -- Above 2^53, adjacent significands can round to the same integer.
      , "900719925474099.1", "9007199254740993e-22", "9007199254740994e-22"
      , "0.12345678901234566", "0.12345678901234567"
      -- Two ways to write 2^64 - 1.
      , "18446744073709551615", "1844674407370955161.5e1"

      -- 10^22 is the largest power of ten that a Double represents exactly.
      , "1e22", "1e23", "-12.34e-20", "6e-23"
      -- Multiplying the significand by ten puts it just below or above 2^54.
      , "1801439850948198e23", "1801439850948201e23"

      -- Values on either side of half the smallest positive Double.
      , "1.99e-324", "2.47e-324", "2.48e-324", "25e-325"
      , "0.01e-323", "0.50e-323"
      -- A large exponent alone doesn't imply overflow.
      , "0.1e309", "0.1e310", "17976931348623157e292", "0e400"

      -- The intermediate powers of ten overflow a Double, but the results fit.
      , "1.25" ++ replicate 1000 '0'
      , "1" ++ replicate 1000 '0' ++ "e-1000"
      , "0." ++ replicate 999 '0' ++ "1e1000"
      ]

double_negative_zero :: Property
double_negative_zero = once $ conjoin
  [ counterexample s $
      fmap check (T.double (T.pack s)) === Right (True, "") .&&.
      fmap check (TL.double (TL.pack s)) === Right (True, "")
  | s <- ["-0", "-0.0", "-2.47e-324", "-1e-400"]
  ]
  where
    check (n, rest) = (isNegativeZero n, rest)

-- 'show' never produces inputs like 123e-310 without a decimal point.
withExponent :: Integer -> Gen String
withExponent m = do
  e <- choose (-400, 399 :: Int)
  pure (show m ++ "e" ++ show e)

t_read_exponent :: Integer -> Property
t_read_exponent m = forAll (withExponent m) $ \s ->
  let t = T.pack s
      expected = Right (read s :: Double, mempty)
  in T.rational t === expected .&&. T.double t === expected

tl_read_exponent :: Integer -> Property
tl_read_exponent m = forAll (withExponent m) $ \s ->
  let t = TL.pack s
      expected = Right (read s :: Double, mempty)
  in TL.rational t === expected .&&. TL.double t === expected

-- | The number of exponent digits that always fit in an 'Int'.
exponentDigits :: Int
exponentDigits = (finiteBitSize (0 :: Int) - 1) * 3 `div` 10

-- | Numbers with the largest and smallest exponents that are in range.
atExponentBounds :: [String]
atExponentBounds = ["1e" ++ nines, "1e-" ++ nines]
  where nines = replicate exponentDigits '9'

-- | Numbers with exponents just out of range, and far out of range.
outOfExponentRange :: [String]
outOfExponentRange =
  [ "1e1" ++ zeros, "1e-1" ++ zeros
  , "1e" ++ show (maxBound :: Int), "1e" ++ show (minBound :: Int)
  , "1e18446744073709551616" ]
  where zeros = replicate exponentDigits '0'

testRead :: TestTree
testRead =
  testGroup "read" [
    testProperty "t_decimal_int" t_decimal_int,
    testProperty "tl_decimal_int" tl_decimal_int,
    testProperty "t_hexadecimal_int" t_hexadecimal_int,
    testProperty "tl_hexadecimal_int" tl_hexadecimal_int,

    testProperty "t_decimal_integer" t_decimal_integer,
    testProperty "tl_decimal_integer" tl_decimal_integer,
    testProperty "t_hexadecimal_integer" t_hexadecimal_integer,
    testProperty "tl_hexadecimal_integer" tl_hexadecimal_integer,

    testProperty "tl_decimal without digits" $
      (TL.decimal :: TL.Reader Int) "!" === Left "input does not start with a digit",
    testProperty "tl_hexadecimal without digits after 0x" $
      (TL.hexadecimal :: TL.Reader Int) "0xG" === Left "input does not start with a hexadecimal digit",

    testProperty "t_double" t_read_double,
    testProperty "tl_double" tl_read_double,
    testProperty "tl_double incomplete exponent" $
      TL.double (TL.fromChunks ["3.5", "e", "+", "!"]) === Right (3.5, "e+!"),
    testProperty "double rounding" double_rounding,
    testProperty "double negative zero" double_negative_zero,
    testProperty "double incomplete fraction" $
      T.double "3.e4" === Right (3, ".e4") .&&.
      TL.double (TL.fromChunks ["3.", "e4"]) === Right (3, ".e4"),

    testProperty "t_rational" t_read_rational,
    testProperty "t_rational 1.3e-2" (t_read_rational 1.3e-2),
    testProperty "tl_rational" tl_read_rational,
    testProperty "tl_rational 9e-3" (tl_read_rational 9e-3),
    testProperty "tl_rational incomplete fraction" $
      TL.rational "3.foo" === Right (3 :: Double, ".foo"),
    testProperty "t_read_exponent" t_read_exponent,
    testProperty "tl_read_exponent" tl_read_exponent,

    localOption (mkTimeout 100000) $ testGroup "DDoS attacks" [
      testProperty "t_double large positive exponent" $
        T.double (T.pack "1.1e100000000") === Right (1 / 0, mempty),
      testProperty "t_double large negative exponent" $
        T.double (T.pack "1.1e-100000000") === Right (0.0, mempty),
      testProperty "tl_double large positive exponent" $
        TL.double (TL.pack "1.1e100000000") === Right (1 / 0, mempty),
      testProperty "tl_double large negative exponent" $
        TL.double (TL.pack "1.1e-100000000") === Right (0.0, mempty),

      testProperty "t_rational large positive exponent" $
        T.rational (T.pack "1.1e100000000") === Right (1 / 0 :: Double, mempty),
      testProperty "t_rational large negative exponent" $
        T.rational (T.pack "1.1e-100000000") === Right (0.0 :: Double, mempty),
      testProperty "tl_rational large positive exponent" $
        TL.rational (TL.pack "1.1e100000000") === Right (1 / 0 :: Double, mempty),
      testProperty "tl_rational large negative exponent" $
        TL.rational (TL.pack "1.1e-100000000") === Right (0.0 :: Double, mempty),

      testProperty "t_double exponent at the bounds" $
        map (T.double . T.pack) atExponentBounds === [Right (1 / 0, mempty), Right (0.0, mempty)],
      testProperty "tl_double exponent at the bounds" $
        map (TL.double . TL.pack) atExponentBounds === [Right (1 / 0, mempty), Right (0.0, mempty)],
      testProperty "t_rational exponent at the bounds" $
        map (T.rational . T.pack) atExponentBounds === [Right (1 / 0 :: Double, mempty), Right (0.0, mempty)],
      testProperty "tl_rational exponent at the bounds" $
        map (TL.rational . TL.pack) atExponentBounds === [Right (1 / 0 :: Double, mempty), Right (0.0, mempty)],

      testProperty "t_double exponent out of range" $
        conjoin [T.double (T.pack t) === Left "exponent out of range" | t <- outOfExponentRange],
      testProperty "tl_double exponent out of range" $
        conjoin [TL.double (TL.pack t) === Left "exponent out of range" | t <- outOfExponentRange],
      testProperty "t_rational exponent out of range" $
        conjoin [T.rational (T.pack t) === (Left "exponent out of range" :: Either String (Double, T.Text)) | t <- outOfExponentRange],
      testProperty "tl_rational exponent out of range" $
        conjoin [TL.rational (TL.pack t) === (Left "exponent out of range" :: Either String (Double, TL.Text)) | t <- outOfExponentRange],

      testProperty "t_double long exponent" $ once $
        T.double (T.append "1e" (T.replicate 10000 "9")) === Left "exponent out of range",
      testProperty "tl_double long exponent" $ once $
        TL.double (TL.append "1e-" (TL.replicate 10000 "9")) === Left "exponent out of range",
      testProperty "t_double exponent with many leading zeros" $ once $
        T.double (T.concat ["1e-", T.replicate 10000 "0", "3"]) === Right (1.0e-3, mempty),
      testProperty "tl_double exponent with many leading zeros" $ once $
        TL.double (TL.concat ["1e", TL.replicate 10000 "0", "3"]) === Right (1000.0, mempty)
      ]

    ]
