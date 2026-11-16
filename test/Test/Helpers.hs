{-# LANGUAGE OverloadedStrings #-}

module Test.Helpers
  ( withMockedOutput,
    assertApproxEqual,
    a,
    p,
    t,
    price,
    defaultOptions,
    calcFixture,
    mkTradeRow,
    withHomeDirectory,
  )
where

import Control.Exception (finally)
import Data.IORef (IORef, modifyIORef, newIORef)
import Data.Text (Text)
import Data.Time (Day)
import Hledger.Data.Amount (mixedAmount, nullamt)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types
  ( Amount (acommodity, aquantity),
    Posting (paccount, pamount, ptransaction),
    PriceDirective (..),
    Quantity,
    Transaction (tdate, tdescription, tpostings),
    nullsourcepos,
  )
import Hledger.Ukcgt (CgtRow (..))
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure)

withMockedOutput :: ((Text -> IO ()) -> IO a) -> IO (IORef [Text], a)
withMockedOutput action = do
  ref <- newIORef []
  let mockPutStrLn text = modifyIORef ref (\ls -> ls ++ [text])
  result <- action mockPutStrLn
  pure (ref, result)

assertApproxEqual :: (Show a, Ord a, Num a) => String -> a -> a -> a -> Assertion
assertApproxEqual msg expected actual delta =
  assertBool
    (msg ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    (abs (expected - actual) < delta)

a :: Text -> Quantity -> Amount
a comm qty = nullamt {acommodity = comm, aquantity = qty}

p :: Text -> Quantity -> Text -> Posting
p acct qty comm = nullposting {paccount = acct, pamount = mixedAmount $ a comm qty}

t :: Day -> Text -> [Posting] -> Transaction
t date desc postings = txn
  where
    txn = nulltransaction {tdate = date, tdescription = desc, tpostings = map setTxn postings}
    setTxn p' = p' {ptransaction = Just txn}

price :: Day -> Text -> Text -> Quantity -> PriceDirective
price date fromComm toComm qty =
  PriceDirective
    { pdsourcepos = nullsourcepos,
      pddate = date,
      pdcommodity = fromComm,
      pdamount = a toComm qty
    }

defaultOptions :: Lib.Options
defaultOptions =
  Lib.Options
    { Lib.journalFile = Nothing,
      Lib.commodities = [],
      Lib.targetCurrency = "£",
      Lib.accountQuery = Lib.defaultAccountQuery,
      Lib.feesAcctRegex = Lib.defaultFeesRegex,
      Lib.stampDutyAcctRegex = Lib.defaultStampDutyRegex,
      Lib.outputFormat = Lib.OutputText,
      Lib.hledgerDebug = Nothing
    }

calcFixture :: FilePath -> Text -> IO Calc.CgtReport
calcFixture path comm = do
  let opts = defaultOptions {Lib.commodities = [comm]}
  rowsRes <- Lib.readJournalRows path opts
  rows <- either assertFailure pure rowsRes
  either (assertFailure . Calc.formatCalcError) pure (Calc.calculateCommodityCgt comm rows)

mkTradeRow :: Day -> Lib.TradeType -> Text -> Quantity -> Quantity -> Quantity -> CgtRow
mkTradeRow d ty comm qty gross fees =
  TradeRow
    { trDate = d,
      trType = ty,
      trCommodity = comm,
      trQty = qty,
      trPrice = if qty /= 0 then gross / qty else 0,
      trGrossAmount = gross,
      trExpenses = fees,
      trTax = 0,
      trBalance = 0,
      trNotes = ""
    }

withHomeDirectory :: FilePath -> IO () -> IO ()
withHomeDirectory tmpDir action = do
  oldHome <- lookupEnv "HOME"
  setEnv "HOME" tmpDir
  action `finally` maybe (unsetEnv "HOME") (setEnv "HOME") oldHome
