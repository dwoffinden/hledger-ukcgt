module TestMain (main) where

import Test.Calc (testCalc)
import Test.Export (testExport)
import Test.Extract (testExtract)
import Test.ReportText (testReportText)
import Test.SpinOff (testSpinOffs)
import Test.Tasty (TestTree, defaultMain, testGroup)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "hledger-ukcgt Core Tests"
    [ testExtract,
      testSpinOffs,
      testCalc,
      testReportText,
      testExport
    ]
