module Day02Spec where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Day02 (Program (..), Waypoint (..), parsedInput, part1)
import FileLoader (getTextFromFile)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "Day 02" $ do
  bigInput <- runIO $ getTextFromFile "test/day02_input.txt"

  it "big input parses correctly" $
    isRight (parsedInput bigInput) `shouldBe` True

  it "obbvb input parses correctly" $
    parsedInput "obbvb" `shouldBe` Right (Program $ Orange :| [Blue, Blue, Violet, Blue])

  it "part 1 solution on obbvb input is 16" $
    part1 "obbvb" `shouldBe` Right 16

  it "part 1 solution on roygbv input is 11" $
    part1 "roygbv" `shouldBe` Right 11

  it "part 1 solution on vbgyor input is 30" $
    part1 "vbgyor" `shouldBe` Right 30

  it "part 1 solution on vvvvvv input is 35" $
    part1 "vvvvvv" `shouldBe` Right 35

  it "part 1 solution on big input is 3930" $
    part1 bigInput `shouldBe` Right 3930
