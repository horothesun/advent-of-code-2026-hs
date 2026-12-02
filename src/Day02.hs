{-# LANGUAGE DerivingVia #-}

module Day02 where

import Control.Applicative (Alternative ((<|>)))
import qualified Control.Monad.Combinators.NonEmpty as CNE
import Data.Either.Combinators (mapLeft)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec (Parsec, runParser)
import Text.Megaparsec.Char (char)

type Parser = Parsec Void Text

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Show, Enum, Bounded)

newtype Program = Program (NonEmpty Waypoint)
  deriving (Eq, Show)

waypointP :: Parser Waypoint
waypointP =
  Red <$ char 'r'
    <|> Orange <$ char 'o'
    <|> Yellow <$ char 'y'
    <|> Green <$ char 'g'
    <|> Blue <$ char 'b'
    <|> Violet <$ char 'v'

programP :: Parser Program
programP = Program <$> CNE.some waypointP

distanceFromTo :: Waypoint -> Waypoint -> Int
distanceFromTo Red Red = 6
distanceFromTo Red Orange = 1
distanceFromTo Red Yellow = 2
distanceFromTo Red Green = 3
distanceFromTo Red Blue = 4
distanceFromTo Red Violet = 5
distanceFromTo Orange Red = 5
distanceFromTo Orange Orange = 6
distanceFromTo Orange Yellow = 1
distanceFromTo Orange Green = 2
distanceFromTo Orange Blue = 3
distanceFromTo Orange Violet = 4
distanceFromTo Yellow Red = 4
distanceFromTo Yellow Orange = 5
distanceFromTo Yellow Yellow = 6
distanceFromTo Yellow Green = 1
distanceFromTo Yellow Blue = 2
distanceFromTo Yellow Violet = 3
distanceFromTo Green Red = 3
distanceFromTo Green Orange = 4
distanceFromTo Green Yellow = 5
distanceFromTo Green Green = 6
distanceFromTo Green Blue = 1
distanceFromTo Green Violet = 2
distanceFromTo Blue Red = 2
distanceFromTo Blue Orange = 3
distanceFromTo Blue Yellow = 4
distanceFromTo Blue Green = 5
distanceFromTo Blue Blue = 6
distanceFromTo Blue Violet = 1
distanceFromTo Violet Red = 1
distanceFromTo Violet Orange = 2
distanceFromTo Violet Yellow = 3
distanceFromTo Violet Green = 4
distanceFromTo Violet Blue = 5
distanceFromTo Violet Violet = 6

parsedInput :: Text -> Either Text Program
parsedInput = mapLeft (T.pack . show) . runParser programP ""

part1 :: Text -> Either Text Int
part1 = fmap part1' . parsedInput

start :: Waypoint
start = Red

part1' :: Program -> Int
part1' (Program ws) = sum $ (uncurry distanceFromTo) <$> fromTos
 where
  fromTos = NE.zip (NE.cons start ws) ws
