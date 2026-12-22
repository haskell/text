{-# LANGUAGE CPP #-}

-- |
-- Module      : Data.Text.Internal.Read
-- Copyright   : (c) 2014 Bryan O'Sullivan
--
-- License     : BSD-style
-- Maintainer  : bos@serpentine.com
-- Stability   : experimental
-- Portability : GHC
--
-- Common internal functions for reading textual data.
module Data.Text.Internal.Read
    (
      IReader
    , IParser(..)
    , T(..)
    , decimalToDouble
    , fromDecimalInteger
    , digitToInt
    , hexDigitToInt
    , maxExponentDigits
    , perhaps
    , catchOrBind
    , err
    , snapshot
    , reset
    ) where

import Control.Applicative as App (Applicative(..))
import Control.Arrow (first)
import Control.Monad (ap)
import Data.Bits (finiteBitSize, shiftR)
import Data.Char (ord)
import Data.Int (Int64)
import Data.Ratio ((%))

type IReader t a = t -> Either String (a,t)

newtype IParser t a = P {
      runP :: IReader t a
    }

instance Functor (IParser t) where
    fmap f m = P $ fmap (first f) . runP m

instance Applicative (IParser t) where
    pure a = P $ \t -> Right (a,t)
    {-# INLINE pure #-}
    (<*>) = ap

instance Monad (IParser t) where
    return = App.pure
    m >>= k  = P $ \t -> case runP m t of
                           Left msg     -> Left msg
                           Right (a,t') -> runP (k a) t'
    {-# INLINE (>>=) #-}

-- If we ever need a `MonadFail` instance the definition below can be used
--
-- > instance MonadFail (IParser t) where
-- >   fail msg = P $ \_ -> Left msg
--
-- But given the code compiles fine with a post-MFP GHC 8.6+ we don't need
-- one just yet.

-- A sequence of decimal digits, with its length including leading zeros.
data T = T !Integer !Int

-- Before GHC 9.2, 'fromInteger' can truncate large integers when converting
-- to 'Double'. Use 'fromRational' for values outside the exact range.
fromDecimalInteger :: Fractional a => Integer -> a
{-# INLINE fromDecimalInteger #-}
#if !MIN_VERSION_base(4,16,0)
fromDecimalInteger n | n > 2 ^ (53 :: Int) = fromRational (n % 1)
#endif
fromDecimalInteger n = fromInteger n

-- | Convert the unsigned whole and fractional parts and the signed exponent.
decimalToDouble :: Integer -> T -> Int -> Double
decimalToDouble real (T frac fracDigits) power
  | real == 0 && frac == 0 = 0
  -- Avoid building a huge denominator for e.g. 1e-100000000. If the
  -- whole part is below 2^k, the mantissa is below 10^k, so scaling
  -- by 10^(-324-k) rounds to zero. Otherwise k is bounded by its bit size.
  | power <= -324 && real `shiftR` (-324 - power) == 0 = 0
  | e > 308 = 1 / 0
  -- Clinger's fast path. Powers through 10^22 are exact since 5^22 fits
  -- in 53 bits. The parts are nonnegative, so if m is below 2^53 then
  -- every intermediate integer was exact too. Use a strict comparison
  -- because 2^53 + 1 rounds down to 2^53.
  | -22 <= e && e <= 22 && fracDigits <= 22 && m < 2 ^ (53 :: Int) =
      if e < 0 then m / 10 ^ negate e else m * 10 ^ e
  | e == 0 = fromDecimalInteger n
  | e < 0 = fromRational (n % 10 ^ negate e)
  | otherwise = fromDecimalInteger (n * 10 ^ e)
  where
    m = fromInteger real * 10 ^ fracDigits + fromInteger frac
    n | fracDigits == 0 = real
      | real == 0 = frac
      | otherwise = real * 10 ^ fracDigits + frac
    -- Subtracting the fractional digit count can overflow a 32-bit Int.
    e = fromIntegral power - fromIntegral fracDigits :: Int64

-- | The number of digits that always fit in an 'Int'. An exponent with more
-- significant digits is out of range.
maxExponentDigits :: Int
maxExponentDigits = (finiteBitSize (0 :: Int) - 1) * 3 `div` 10

-- | @catchOrBind p q k@ runs @p@; if it fails, runs @q@ on the same input
-- instead, and otherwise continues with @k@, whose failures are not caught.
catchOrBind :: IParser t a -> IParser t b -> (a -> IParser t b) -> IParser t b
catchOrBind p q k = P $ \t -> case runP p t of
  Left _       -> runP q t
  Right (a,t') -> runP (k a) t'

err :: String -> IParser t a
err msg = P $ \_ -> Left msg

-- | The remaining input, to go back to with 'reset'.
snapshot :: IParser t t
snapshot = P $ \t -> Right (t,t)

reset :: t -> a -> IParser t a
reset t a = P $ \_ -> Right (a,t)

perhaps :: a -> IParser t a -> IParser t a
perhaps def m = P $ \t -> case runP m t of
                            Left _      -> Right (def,t)
                            r@(Right _) -> r

hexDigitToInt :: Char -> Int
hexDigitToInt c
    | to0 < 10  = wordToInt to0
    | toa < 6   = wordToInt toa + 10
    | otherwise = wordToInt toA + 10
    where
        ordW = intToWord (ord c)
        to0 = ordW - intToWord (ord '0')
        toa = ordW - intToWord (ord 'a')
        toA = ordW - intToWord (ord 'A')

digitToInt :: Char -> Int
digitToInt c = ord c - ord '0'

intToWord :: Int -> Word
intToWord = fromIntegral

wordToInt :: Word -> Int
wordToInt = fromIntegral
