{-# LANGUAGE DerivingVia #-}

module Day01 where

import Control.Applicative.Combinators.NonEmpty (sepEndBy1)
import Data.Either.Combinators (mapLeft)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec (Parsec, runParser)
import Text.Megaparsec.Char (newline)
import qualified Text.Megaparsec.Char.Lexer as Lexer

type Parser = Parsec Void Text

newtype ContainerId = ContainerId Int
  deriving (Eq, Show)
  deriving (Ord) via Int

containerIdP :: Parser ContainerId
containerIdP = ContainerId <$> Lexer.decimal

inputP :: Parser (NonEmpty ContainerId)
inputP = sepEndBy1 containerIdP newline

parsedInput :: Text -> Either Text (NonEmpty ContainerId)
parsedInput = mapLeft (T.pack . show) . runParser inputP ""

part1 :: Text -> Either Text Int
part1 t = parsedInput t >>= part1'

part1' :: NonEmpty ContainerId -> Either Text Int
part1' cs =
  let sortedContainerIds =
        NE.head <$> (L.reverse $ L.sortBy (\as bs -> compare (NE.length as) (NE.length bs)) (NE.group $ NE.sort cs))
   in case sortedContainerIds of
        ContainerId c1 : ContainerId c2 : ContainerId c3 : _ -> Right $ c1 * c2 * c3
        _ -> Left "Not enough distinct container IDs"
