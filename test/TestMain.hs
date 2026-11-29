module TestMain (main) where

import Test.Calc (testCalc)
import Test.Eri (testEri)
import Test.Export (testExport)
import Test.Extract (testExtract)
import Test.Income (testIncome)
import Test.ReportText (testReportText)
import Test.SpinOff (testSpinOffs)
import Test.Tasty (TestTree, defaultMain, localOption, testGroup)
import Test.Tasty.Runners (NumThreads (..))

main :: IO ()
main = defaultMain (localOption (NumThreads 1) tests)

tests :: TestTree
tests =
  testGroup
    "hledger-ukcgt Core Tests"
    [ testExtract,
      testSpinOffs,
      testEri,
      testIncome,
      testCalc,
      testReportText,
      testExport
    ]
