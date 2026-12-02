#!/bin/bash

AOC_DAY="$1"

[[ -z "${AOC_DAY}" ]] && echo "Error: AoC day must be passed as first argument" && exit 10

cat <<EOT >> "src/Day${AOC_DAY}.hs"
{-# LANGUAGE DerivingVia #-}

module Day${AOC_DAY} where

import Data.Either.Combinators (mapLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec (Parsec, runParser)
import Text.Megaparsec.Char (string)

type Parser = Parsec Void Text

newtype Input = Input Text deriving (Eq, Show)

inputP :: Parser Input
inputP = Input <$> string "some text"

parsedInput :: Text -> Either Text Input
parsedInput = mapLeft (T.pack . show) . runParser inputP ""

part1 :: Text -> Either Text Int
part1 t = const 42 <$> parsedInput t
EOT

touch "test/day${AOC_DAY}_input.txt"

cat <<EOT >> "test/Day${AOC_DAY}Spec.hs"
{-# LANGUAGE QuasiQuotes #-}

module Day${AOC_DAY}Spec where

import Data.Either (isLeft)
import Data.Text (Text)
import Day${AOC_DAY} (Input (Input), parsedInput, part1)
import FileLoader (getTextFromFile)
import NeatInterpolation (trimming)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "Day ${AOC_DAY}" $ do
  bigInput <- runIO $ getTextFromFile "test/day${AOC_DAY}_input.txt"

  it "big input parses incorrectly" $
    isLeft (parsedInput bigInput) \`shouldBe\` True

  it "small input parses correctly" $
    parsedInput smallInput \`shouldBe\` Right (Input "some text")

  it "part 1 solution on small input is 42" $
    part1 smallInput \`shouldBe\` Right 42

smallInput :: Text
smallInput =
  [trimming|
    some text
    |]
EOT
