module Main (main) where

import Test.Hspec
import DayOne
import DayTwo

main :: IO ()
main = hspec $ do
    describe "day one" $ do
        describe "part one" $ do
            it "returns the correct result for my input" $ do
                multiplyThreeMostCommonCodes `shouldBe` pure 52416072
        describe "part two" $ do
            it "returns the correct result for my input" $ do
                multiplyThreeLeastCommonCodes `shouldBe` pure 21901376
    describe "day two" $
        describe "part one" $ do
            it "returns the correct result for my input" $ do
                computeTravelDistance `shouldBe` pure 3840
            it "returns correct result with modulo solution" $ do
                computeTravelDistance' `shouldBe` pure 3840

