{-# LANGUAGE QuasiQuotes #-}

module Day01Spec where

import Data.Text (Text)
import qualified Data.Text as T
import Day01 (day01)
import FileLoader (getLinesFromFile)
import NeatInterpolation (trimming)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "Day 01" $ do
  bigInput <- runIO $ getLinesFromFile "test/day01_input.txt"

  it "load big input from file" $
    length bigInput `shouldBe` 1

  it "day01 returns 'Day 01'" $
    day01 `shouldBe` "Day 01"

smallInput :: [Text]
smallInput =
  T.splitOn
    "\n"
    [trimming|
      1000
      2000
      3000

      4000
      |]
