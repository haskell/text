{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}

-- | Decimal conversion shared by the strict and lazy text readers.
module Data.Text.Internal.Read.Double
    ( decimalToDouble
    , fromDecimalInteger
    , integerPowerOfTen
    ) where

import Data.Array.Unboxed (UArray, (!), listArray)
import Data.Bits (shiftR)
import Data.Int (Int64)
#if !MIN_VERSION_base(4,16,0)
import Data.Ratio ((%))
#endif
import GHC.Float (expts10, maxExpt10, rationalToDouble)

-- A Double represents every integer from 0 through 2^53 exactly.
maxExactInteger :: Integer
maxExactInteger = 2 ^ (53 :: Int)

-- 10^k is exact while 5^k fits in the 53-bit significand of a Double.
maxExactExponent :: Int
maxExactExponent = 22

powersOfTen :: UArray Int Double
powersOfTen = listArray (0, maxExactExponent) (iterate (* 10) 1)

-- Before GHC 9.2, 'fromInteger' can truncate large integers when converting
-- to 'Double'. See https://gitlab.haskell.org/ghc/ghc/-/issues/15926
fromDecimalInteger :: Fractional a => Integer -> a
{-# INLINE fromDecimalInteger #-}
#if !MIN_VERSION_base(4,16,0)
fromDecimalInteger n | n > maxExactInteger = fromRational (n % 1)
#endif
fromDecimalInteger n = fromInteger n

-- | Both @floaty@ parsers pass nonnegative whole and fractional parts
-- and a signed exponent. They apply the sign of the number afterwards.
-- The digit count includes leading zeros, so @0 <= frac < 10^fracDigits@.
-- For example, @12.003e4@ gives @12 3 3 4@.
-- The lazy reader's digit count can exceed the range of a 32-bit Int.
decimalToDouble :: Integer -> Integer -> Int64 -> Int -> Double
decimalToDouble real frac !fracDigits !power
  -- Zero and exponents that guarantee underflow or overflow.
  | real == 0 && frac == 0 = 0
  | underflowsToZero real 0 = 0
  | real == 0 && underflowsToZero frac fracDigits = 0
  | overflowsToInfinity = 1 / 0

  -- Clinger's fast path. Only the final multiplication or division
  -- may round.
  | powersAreExact && significandIsExact =
      let scale = powersOfTen ! min (abs k) maxExactExponent
      in if k < 0 then m / scale else m * scale

  -- Exact fallback. The denominator is always positive, so we can
  -- use rationalToDouble without reducing the fraction first.
  | power == 0 =
      -- The denominator also scales the whole part.
      let d = integerPowerOfTen fracDigits
      in rationalToDouble (combineDigits d) d
  | fromIntegral power == fracDigits = fromDecimalInteger n
  | e < 0 = rationalToDouble n (integerPowerOfTen (negate e))
  | otherwise = fromDecimalInteger (n * integerPowerOfTen e)
  where
    -- The smallest positive Double is about 4.94e-324. Any value
    -- below 2e-324 is less than half that and rounds to zero.
    underflowExponent = -324
    underflowLimit = 2

    -- Each step below -324 divides the number by 10. Shifting right
    -- one bit per step divides by 2 instead. If even that leaves a
    -- whole part below 2, we can return zero without building a large
    -- power of 10.
    {-# INLINE underflowsToZero #-}
    underflowsToZero :: Integer -> Int64 -> Bool
    underflowsToZero coefficient places
      | fromIntegral power > cutoff = False
      | otherwise = coefficient `shiftR` bits < underflowLimit
      where
        -- Compare power - places with -324 without risking overflow.
        cutoff = underflowExponent + places
        steps = toInteger cutoff - toInteger power
        bits = fromInteger (min steps maxShift)

    -- shiftR takes an Int. Shifting fewer bits can leave a larger
    -- whole part, in which case the exact conversion decides.
    maxShift = toInteger (maxBound :: Int)

    -- A nonzero whole part gives a lower bound of 10^power.
    -- With only fractional digits the lower bound is 10^e instead.
    maxFiniteExponent = 308
    overflowsToInfinity = power > maxFiniteExponent &&
                          (real /= 0 || e > toInteger maxFiniteExponent)

    -- These bounds also ensure that power - digits fits in an Int.
    powersAreExact = fracDigits <= fromIntegral maxExactExponent &&
                     power >= digits - maxExactExponent &&
                     power <= digits + 2 * maxExactExponent
    digits = fromIntegral fracDigits

    k = power - digits
    -- When k exceeds 22, fold the excess power of ten into the
    -- significand m. For example, 3e24 becomes 300 * 10^22.
    m :: Double
    m | k <= maxExactExponent = x
      | otherwise = x * (powersOfTen ! (k - maxExactExponent))
      where x = fromInteger real * (powersOfTen ! digits) + fromInteger frac

    -- Between 2^53 and 2^54 only even integers are exact. Check the
    -- original digits because 2^53 + 1 rounds down to 2^53.
    significandIsExact = m < fromInteger maxExactInteger ||
                         (m < 2 * fromInteger maxExactInteger && isEven)
    -- Folding an extra power of ten into m always makes it even.
    isEven = k > maxExactExponent || even (if fracDigits == 0 then real else frac)

    n :: Integer
    n | fracDigits == 0 = real
      | otherwise = combineDigits (integerPowerOfTen fracDigits)

    combineDigits scale
      | real == 0 = frac
      | otherwise = real * scale + frac

    -- The adjusted exponent or its negation may not fit in Int64.
    e :: Integer
    e = toInteger power - toInteger fracDigits

-- Use GHC's table for common powers of ten. For larger powers, only
-- narrow the exponent to Int when it fits (lazy Text uses Int64).
integerPowerOfTen :: Integral a => a -> Integer
{-# INLINE integerPowerOfTen #-}
integerPowerOfTen d
  | d <= fromIntegral maxExpt10 = expts10 ! fromIntegral d
  | d <= fromIntegral (maxBound :: Int) = 10 ^ (fromIntegral d :: Int)
  | otherwise = 10 ^ d
