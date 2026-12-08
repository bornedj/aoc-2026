module Main (main) where

import Test.Hspec
import DayOne
import DayTwo
import DayThree

main :: IO ()
main = hspec $ do
    describe "day one" $ do
        describe "part one" $ do
            it "returns the correct result for my input" $ do
                multiplyThreeMostCommonCodes `shouldReturn` 52416072
        describe "part two" $ do
            it "returns the correct result for my input" $ do
                multiplyThreeLeastCommonCodes `shouldReturn` 21901376
    describe "day two" $ do
        describe "part one" $ do
            it "returns the correct result for my input" $ do
                computeTravelDistance `shouldReturn` 3840
            it "returns correct result with modulo solution" $ do
                computeTravelDistance' `shouldReturn` 3840
        describe "part two" $ do
            it "returns the correct result for my input" $ do
                computeMaxTravelDistance `shouldReturn` 6493
    describe "day three" $ do
        describe "part one" $ do
            it "returns the correct result for my input" $ do
                countTreeSquares `shouldReturn` 300
        describe "part two" $ do
            it "returns the correct result for my input" $ do
                countRotatedTreeSquares `shouldReturn` 1219
