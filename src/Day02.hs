{-# LANGUAGE DerivingVia #-}

module Day02 where

import Control.Applicative (Alternative ((<|>)))
import Data.Either.Combinators (mapLeft)
import Data.List (unfoldr)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Safe (headMay)
import Text.Megaparsec (Parsec, many, runParser)
import Text.Megaparsec.Char (char)

type Parser = Parsec Void Text

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Show, Ord, Enum, Bounded)

newtype Program = Program [Waypoint]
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
programP = Program <$> many waypointP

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

start :: Waypoint
start = Red

part1 :: Text -> Either Text Int
part1 = fmap part1' . parsedInput

part1' :: Program -> Int
part1' (Program ws) = sum $ (uncurry distanceFromTo) <$> fromTos
 where
  fromTos = zip (start : ws) ws

type ProgramStats = Map Waypoint Int

mkProgramStats :: Program -> ProgramStats
mkProgramStats (Program ws) =
  M.fromList
    $ filter (\(_, c) -> c > 0)
    $ (\w -> (w, count w))
      <$> [minBound .. maxBound]
 where
  count :: Waypoint -> Int
  count w = length $ filter ((==) w) ws

furthestFrom :: Waypoint -> NonEmpty Waypoint
furthestFrom Red = Red :| [Violet, Blue, Green, Yellow, Orange]
furthestFrom Orange = Orange :| [Red, Violet, Blue, Green, Yellow]
furthestFrom Yellow = Yellow :| [Orange, Red, Violet, Blue, Green]
furthestFrom Green = Green :| [Yellow, Orange, Red, Violet, Blue]
furthestFrom Blue = Blue :| [Green, Yellow, Orange, Red, Violet]
furthestFrom Violet = Violet :| [Blue, Green, Yellow, Orange, Red]

rearrangeProgram :: Program -> Program
rearrangeProgram p = Program ws
 where
  wcs =
    unfoldr
      ( \(from, stats) ->
          let (nextBestAndCount, newStats) = step from stats
           in (\(nextBest, count) -> ((nextBest, count), (nextBest, newStats))) <$> nextBestAndCount
      )
      (start, mkProgramStats p)
  ws = wcs >>= \(w, c) -> w : replicate (c - 1) w

step :: Waypoint -> ProgramStats -> (Maybe (Waypoint, Int), ProgramStats)
step from stats = (nextBestAndCount, newProgramStats)
 where
  nextBestAndCount = headMay $ mapMaybe (\w -> (\c -> (w, c)) <$> M.lookup w stats) $ NE.toList $ furthestFrom from
  newProgramStats = maybe stats (\(w, _) -> M.delete w stats) nextBestAndCount

part2 :: Text -> Either Text Int
part2 = fmap (part1' . rearrangeProgram) . parsedInput
