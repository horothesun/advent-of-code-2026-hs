{-# LANGUAGE QuasiQuotes #-}

module Day01Spec where

import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import Day01 (ContainerId (ContainerId), inputP, parsedInput, part1, part2)
import FileLoader (getTextFromFile)
import NeatInterpolation (trimming)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "Day 01" $ do
  bigInput <- runIO $ getTextFromFile "test/day01_input.txt"

  it "big input parses correctly" $
    NE.length <$> (parsedInput bigInput) `shouldBe` Right 1970

  it "small input parses correctly" $
    parsedInput smallInput
      `shouldBe` Right
        ( ContainerId 57
            :| [ ContainerId 57
               , ContainerId 55
               , ContainerId 57
               , ContainerId 76
               , ContainerId 78
               , ContainerId 57
               , ContainerId 45
               , ContainerId 43
               , ContainerId 78
               , ContainerId 43
               , ContainerId 76
               , ContainerId 43
               , ContainerId 78
               , ContainerId 57
               , ContainerId 45
               , ContainerId 57
               , ContainerId 76
               , ContainerId 43
               , ContainerId 43
               , ContainerId 76
               ]
        )

  it "part 1 solution on small input is 186276" $
    part1 smallInput `shouldBe` Right 186276

  it "part 1 solution on big input is 51261734" $
    part1 bigInput `shouldBe` Right 51261734

  it "part 2 solution on small input is 193050" $
    part2 smallInput `shouldBe` Right 193050

  it "part 2 solution on big input is 317759715" $
    part2 bigInput `shouldBe` Right 317759715

smallInput :: Text
smallInput =
  [trimming|
    57
    57
    55
    57
    76
    78
    57
    45
    43
    78
    43
    76
    43
    78
    57
    45
    57
    76
    43
    43
    76
    |]
