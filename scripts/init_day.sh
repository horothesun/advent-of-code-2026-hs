#!/bin/bash

AOC_DAY="$1"

[[ -z "${AOC_DAY}" ]] && echo "Error: AoC day must be passed as first argument" && exit 10

cat <<EOT >> "src/Day${AOC_DAY}.hs"
{-# LANGUAGE DerivingVia #-}

module Day${AOC_DAY} where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR

day${AOC_DAY} :: Text
day${AOC_DAY} = "Day ${AOC_DAY}"
EOT

touch "test/day${AOC_DAY}_input.txt"

cat <<EOT >> "test/Day${AOC_DAY}Spec.hs"
{-# LANGUAGE QuasiQuotes #-}

module Day${AOC_DAY}Spec where

import Data.Text (Text)
import qualified Data.Text as T
import Day${AOC_DAY} (day${AOC_DAY})
import FileLoader (getLinesFromFile)
import NeatInterpolation (trimming)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "Day ${AOC_DAY}" $ do
  bigInput <- runIO $ getLinesFromFile "test/day${AOC_DAY}_input.txt"

  it "load big input from file" $
    length bigInput \`shouldBe\` 1

  it "day${AOC_DAY} returns 'Day ${AOC_DAY}'" $
    day${AOC_DAY} \`shouldBe\` "Day ${AOC_DAY}"

smallInput :: [Text]
smallInput =
  T.splitOn
    "\\n"
    [trimming|
      1000
      2000
      3000

      4000
      |]
EOT
