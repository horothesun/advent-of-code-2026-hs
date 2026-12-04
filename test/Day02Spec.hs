module Day02Spec where

import Data.Either (isRight)
import qualified Data.Map as M
import Day02 (Program (..), Waypoint (..), mkProgramStats, parsedInput, part1, part2, rearrangeProgram)
import FileLoader (getTextFromFile)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "Day 02" $ do
  bigInput <- runIO $ getTextFromFile "test/day02_input.txt"

  it "big input parses correctly" $
    isRight (parsedInput bigInput) `shouldBe` True

  it "obbvb input parses correctly" $
    parsedInput "obbvb" `shouldBe` Right (Program [Orange, Blue, Blue, Violet, Blue])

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

  it "program stats for obbvb are o:1,b:3,v:1" $
    mkProgramStats (Program [Orange, Blue, Blue, Violet, Blue])
      `shouldBe` M.fromList [(Orange, 1), (Blue, 3), (Violet, 1)]

  it "program stats for roygbv are r:1,o:1,y:1,g:1,b:1,v:1" $
    mkProgramStats (Program [Red, Orange, Yellow, Green, Blue, Violet])
      `shouldBe` M.fromList [(Red, 1), (Orange, 1), (Yellow, 1), (Green, 1), (Blue, 1), (Violet, 1)]

  it "program stats for vvvvvv are v:6" $
    mkProgramStats (Program [Violet, Violet, Violet, Violet, Violet, Violet])
      `shouldBe` M.fromList [(Violet, 6)]

  it "rearranged rybryb is rrbbyy" $
    rearrangeProgram (Program [Red, Yellow, Blue, Red, Yellow, Blue])
      `shouldBe` Program [Red, Red, Blue, Blue, Yellow, Yellow]

  it "rearranged vrvbvg is rvvvbg" $
    rearrangeProgram (Program [Violet, Red, Violet, Blue, Violet, Green])
      `shouldBe` Program [Red, Violet, Violet, Violet, Blue, Green]

  it "part 2 solution on rybryb input is 32" $
    part2 "rybryb" `shouldBe` Right 32

  it "part 2 solution on vrvbvg input is 33" $
    part2 "vrvbvg" `shouldBe` Right 33

  it "part 2 solution on groovyyoyo input is 55" $
    part2 "groovyyoyo" `shouldBe` Right 55

  it "part 2 solution on roygbvroygbvroygbv input is 103" $
    part2 "roygbvroygbvroygbv" `shouldBe` Right 103

  it "part 2 solution on big input is 6433" $
    part2 bigInput `shouldBe` Right 6433
