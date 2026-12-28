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
    , digitToInt
    , hexDigitToInt
    , maxExponentDigits
    , decimalToFractional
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

data T = T !Integer !Int

-- | The number of digits that always fit in an 'Int'. An exponent with more
-- significant digits is out of range.
maxExponentDigits :: Int
maxExponentDigits = (finiteBitSize (0 :: Int) - 1) * 3 `div` 10

-- | Convert the unsigned whole and fractional parts and the signed exponent.
--
-- We must be careful to prevent DDoS attacks: if the result type is 'Double',
-- a client rightfully expects 'Data.Text.Read.rational' to operate within
-- bounded memory, so an exponent never costs more than the input is long.
decimalToFractional :: Fractional a => Integer -> Integer -> Integer -> Int -> a
{-# INLINABLE decimalToFractional #-}
decimalToFractional real frac fracDenom power
  -- Zero: no exponent can change it.
  | real == 0 && frac == 0 = 0
  -- Small exponent: convert exactly.
  | - exactPowerLimit < power && power < exactPowerLimit =
      fromRational $ if power >= 0
                     then (n * 10 ^ power) % fracDenom
                     else n % (fracDenom * 10 ^ negate power)
  -- Extreme exponent: apply as much of it exactly as the number of digits
  -- allows, so that a huge or tiny mantissa does not turn into
  -- Infinity or zero on its own, which would give NaN.
  | otherwise = fromRational (mantissa * 10 ^^ k) * 10 ^^ (power - k)
  where
    exactPowerLimit = 1000
    n = real * fracDenom + frac
    mantissa = n % fracDenom
    digits = length (show real) + length (show fracDenom)
    k = max (negate digits) (min digits power)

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
