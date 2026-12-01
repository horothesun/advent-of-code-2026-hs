module FileLoader where

import Data.Functor ((<&>))
import Data.Text (Text, splitOn)
import qualified Data.Text.IO as TIO

getTextFromFile :: FilePath -> IO Text
getTextFromFile filepath = TIO.readFile filepath

getLinesFromFile :: FilePath -> IO [Text]
getLinesFromFile filepath = TIO.readFile filepath <&> splitOn "\n"
