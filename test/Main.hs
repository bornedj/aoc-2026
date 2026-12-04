module Main (main) where

import Test.Hspec
import DayOne

main :: IO ()
main = hspec $ do
    describe "day one" $ do
        it "returns the correct result for my input" $ do
            multiplyThreeMostCommonCodes `shouldBe` return 52416072
