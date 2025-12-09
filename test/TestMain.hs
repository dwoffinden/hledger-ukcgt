-- test/TestMain.hs
module TestMain where

import Test.Tasty
import Test.Tasty.HUnit
import Data.Time (fromGregorian)
import Data.Text (Text)
import qualified Data.Text as T
import Hledger.Data
import Hledger.Data.Valuation (nullPriceOracle)
import Main (processTxn, CsvRow(..)) 

-- Helper function to make an Amount
a :: Text -> Double -> Amount
a comm qty = Amount (T.pack "") (T.pack "") (toRational qty) (T.pack "") (T.pack "") (T.pack "") comm []

-- Helper function to make a Posting
p :: Text -> Double -> Text -> Posting
p acct qty comm = Posting acct (a comm qty) Nothing Nothing Nothing Nothing

-- Helper function to create a simple Transaction
t :: Day -> Text -> [Posting] -> Transaction
t date desc postings = Transaction Nothing date Nothing desc [] postings [] False

-- Mock Transaction for Buy (10 shares at $10.00 each)
buyTxn :: Transaction
buyTxn = t (fromGregorian 2023 1 10) "Stock purchase"
    [ p "assets:broker:GOOG" 10.0 "GOOG"
    , p "assets:bank"      (-100.0) "$"
    , p "expenses:fees"    (-5.0)   "$"
    ]

-- Mock Transaction for Sell (5 shares at $15.00 each)
sellTxn :: Transaction
sellTxn = t (fromGregorian 2023 2 15) "Stock sale"
    [ p "assets:broker:GOOG" (-5.0) "GOOG"
    , p "assets:bank"        75.0   "$"
    ]

-- Mock Transaction for Split (10 -> 20 shares, uses equity:splits)
splitTxn :: Transaction
splitTxn = t (fromGregorian 2023 3 1) "2-for-1 Split"
    [ p "assets:broker:GOOG" 10.0 "GOOG" -- The difference
    , p "equity:splits"      (-10.0) "GOOG" 
    ]

-- Test Cases
testBuyTransaction :: TestTree
testBuyTransaction = testCase "Correctly identifies a Buy and calculates cost/price" $ do
    let oracle = nullPriceOracle -- Mocked oracle
        comm = T.pack "GOOG"
        acct = T.pack "assets:broker"
        initialBal = 0.0 -- Start with 0 shares
        (finalBal, rows) = processTxn oracle comm acct (initialBal, []) buyTxn
        expectedRow = CsvRow (fromGregorian 2023 1 10) "Buy" 10.0 10.50 0.0 105.0 "Stock purchase"

    assertEqual "Final balance should be 10.0" 10.0 finalBal
    -- Cost is $100 (bank) + $5 (fees) = $105. Price is 105 / 10 = $10.50
    assertEqual "Transaction type is Buy" (rType expectedRow) (rType $ head rows)
    assertEqual "Total cost is correct" 105.0 (rCost $ head rows)
    -- Using assertBool with a small delta for floating point comparison
    assertBool "Unit price is correct (10.50)" (abs (10.50 - rPrice (head rows)) < 0.0001)

testSellTransaction :: TestTree
testSellTransaction = testCase "Correctly identifies a Sell and calculates proceeds/price" $ do
    let oracle = nullPriceOracle
        comm = T.pack "GOOG"
        acct = T.pack "assets:broker"
        initialBal = 10.0 -- Start with 10 shares
        (finalBal, rows) = processTxn oracle comm acct (initialBal, []) sellTxn
        -- Proceeds are $75.00. Qty sold is 5. Price is 75/5 = $15.00
        
    assertEqual "Final balance should be 5.0" 5.0 finalBal
    assertEqual "Transaction type is Sell" "Sell" (rType $ head rows)
    assertEqual "Quantity sold is 5.0" 5.0 (rQty1 $ head rows)
    assertEqual "Proceeds are 75.0" 75.0 (rCost $ head rows)
    assertBool "Unit price is correct (15.00)" (abs (15.00 - rPrice (head rows)) < 0.0001)

testSplitTransaction :: TestTree
testSplitTransaction = testCase "Correctly identifies a Split (using running balance)" $ do
    let oracle = nullPriceOracle
        comm = T.pack "GOOG"
        acct = T.pack "assets:broker"
        initialBal = 100.0 -- 100 shares before split
        (finalBal, rows) = processTxn oracle comm acct (initialBal, []) splitTxn
        -- Change is +10.0. Old: 100, New: 110
        
    assertEqual "Final balance should be 110.0" 110.0 finalBal
    assertEqual "Transaction type is Split" "Split" (rType $ head rows)
    assertEqual "Old Qty (rQty1) is 100.0" 100.0 (rQty1 $ head rows)
    assertEqual "New Qty (rQty2) is 110.0" 110.0 (rQty2 $ head rows)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "hledger-ukcgt Core Tests" 
  [ testBuyTransaction
  , testSellTransaction
  , testSplitTransaction
  ]
