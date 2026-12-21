{-# LANGUAGE MultilineStrings #-}

module Main (main) where

import Test.Hspec

import DayOne
import DayTwo
import DayThree
import DayFour
import DayFive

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
    describe "day four" $ do
        let shortestLength = fmap (length . findShortestInstruction) . traverse parseColor
        describe "part one" $ do
            it "returns example one" $ do
                let barcode = "o??v???y"
                shortestLength barcode `shouldBe` Just 5
            it "returns example two" $ do
                let barcode = "??bg?v??"
                shortestLength barcode `shouldBe` Just 4
            it "returns example three" $ do
                let barcode = "??b?????"
                shortestLength barcode `shouldBe` Just 1
            it "returns example four" $ do
                let barcode = "?rv"
                shortestLength barcode `shouldBe` Just 2
            it "returns the example input" $ do
                sum <$> traverse shortestLength (lines exampleBarcodes) `shouldBe` Just 16
            it "returns my unique output" $ do
                computeTotalInstructions `shouldReturn` 7909
        describe "part two" $ do
            it "returns the provided example" $ do
                let barcode = traverse parseColor "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"
                length . findShortestInstruction <$> barcode `shouldBe` Just 16
            it "returns the value for my unique input" $ do
                computeLongInstruction `shouldReturn` 1989
    describe "day five" $ do
        describe "part one" $ do
            it "returns the example" $ do
                let traceBox = parseCandidateMap exampleTraceBox
                DayFive.solve traceBox `shouldBe` 1853455
            it "returns my custom input" $ do
                DayFive.partOne `shouldReturn` 8071106047

exampleBarcodes :: String
exampleBarcodes = """rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"""

exampleTraceBox :: String
exampleTraceBox = """..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
.........."""
