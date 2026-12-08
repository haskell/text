-- | Miscellaneous testing utilities
--
{-# LANGUAGE ScopedTypeVariables #-}
module Tests.Utils
    (
      (=^=)
    , withRedirect
    , withTempFile
    , emptyTempFile
    , inspectionTest
    ) where

import Control.Exception (SomeException, bracket_, evaluate, try)
import Control.Monad (when)
import System.IO.Temp (withSystemTempFile, emptySystemTempFile)
import GHC.IO.Handle.Internals (withHandle)
import System.IO (Handle, hFlush, hIsOpen, hIsWritable)
import Test.QuickCheck (Property, ioProperty, property, (===), counterexample)
import Test.Tasty (TestTree, testGroup)
import Data.Text.Internal.Private (isLibraryBuiltWithRulesEnabled)

-- Ensure that two potentially bottom values (in the sense of crashing
-- for some inputs, not looping infinitely) either both crash, or both
-- give comparable results for some input.
(=^=) :: (Eq a, Show a) => a -> a -> Property
i =^= j = ioProperty $ do
  x <- try (evaluate i)
  y <- try (evaluate j)
  return $ case (x, y) of
    (Left (_ :: SomeException), Left (_ :: SomeException))
                       -> property True
    (Right a, Right b) -> a === b
    e                  -> counterexample ("Divergence: " ++ show e) $ property False
infix 4 =^=
{-# NOINLINE (=^=) #-}

withTempFile :: (FilePath -> Handle -> IO a) -> IO a
withTempFile = withSystemTempFile "crashy.txt"

emptyTempFile :: IO FilePath
emptyTempFile = emptySystemTempFile "crashy.txt"

withRedirect :: Handle -> Handle -> IO a -> IO a
withRedirect tmp h = bracket_ swap swap
  where
    whenM p a = p >>= (`when` a)
    swap = do
      whenM (hIsOpen tmp) $ whenM (hIsWritable tmp) $ hFlush tmp
      whenM (hIsOpen h) $ whenM (hIsWritable h) $ hFlush h
      withHandle "spam" tmp $ \tmph -> do
        hh <- withHandle "spam" h $ \hh ->
          return (tmph,hh)
        return (hh,())

-- | Run an inspection test only if the library was built with rewrite rules
-- enabled. Without them (e.g., when built with @-O0@), its functions have no
-- optimized unfoldings to inline, so the Core that the test inspects is not
-- optimized either, and the test fails even though the test module itself is
-- optimized.
inspectionTest :: TestTree -> TestTree
inspectionTest t
  | isLibraryBuiltWithRulesEnabled = t
  | otherwise = testGroup "skipped: the library was built without rules enabled" []
