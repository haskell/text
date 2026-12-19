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
import Data.Bits (finiteBitSize)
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

-- | Convert the unsigned whole and fractional parts and the signed exponent.
decimalToDouble :: T -> T -> Int -> Double
decimalToDouble (T real realDigits) (T frac fracDigits) power
  -- Bound the powers of ten by the input length, even for huge exponents.
  -- The value is below 10^(power + realDigits), even with leading zeros.
  -- Anything below 10^-324 rounds to zero, and 10^309 overflows.
  | power < 0 && power + realDigits <= -324 = 0
  | n == 0 = 0
  | e > 308 = 1 / 0
  | e == 0 = fromInteger n
  -- Clinger's fast path: both operands are exact, so only the result
  -- rounds. 10^22 is exact because 5^22 fits in 53 bits, but 5^23 doesn't.
  | -22 <= e && e <= 22 && n <= 2 ^ (53 :: Int) =
      if e < 0 then fromInteger n / 10 ^ negate e
               else fromInteger n * 10 ^ e
  | e < 0 = fromRational (n % 10 ^ negate e)
  | otherwise = fromInteger (n * 10 ^ e)
  where
    n | real == 0 = frac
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
