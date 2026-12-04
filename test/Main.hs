module Main (main) where

import Test.Hspec
import DayOne

main :: IO ()
main = hspec $ do
    describe "day one" $ do
        describe "part one" $ do
            it "returns the correct result for my input" $ do
                multiplyThreeMostCommonCodes `shouldBe` pure 52416072
        describe "part two" $ do
            it "returns the correct result for my input" $ do
                multiplyThreeLeastCommonCodes `shouldBe` pure 21901376
