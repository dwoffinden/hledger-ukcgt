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
    mkRestructuringRow,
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
import Hledger.Ukcgt (CgtRow (..), RestructuringRow (..), TradeRow (..))
import qualified Hledger.Ukcgt as Lib
import qualified Hledger.Ukcgt.Calc as Calc
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure)

withMockedOutput :: ((Text -> IO ()) -> IO b) -> IO (IORef [Text], b)
withMockedOutput action = do
  ref <- newIORef []
  let mockPutStrLn text = modifyIORef ref (\ls -> ls ++ [text])
  result <- action mockPutStrLn
  pure (ref, result)

assertApproxEqual :: (Show n, Ord n, Num n) => String -> n -> n -> n -> Assertion
assertApproxEqual msg expected actual delta =
  assertBool
    (msg ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    (abs (expected - actual) < delta)

a :: Text -> Quantity -> Amount
a comm qty = nullamt {acommodity = comm, aquantity = qty}

p :: Text -> Quantity -> Text -> Posting
p acct qty comm = nullposting {paccount = acct, pamount = mixedAmount $ a comm qty}

t :: Day -> Text -> [Posting] -> Transaction
t d desc postings = txn
  where
    txn = nulltransaction {tdate = d, tdescription = desc, tpostings = map setTxn postings}
    setTxn p' = p' {ptransaction = Just txn}

price :: Day -> Text -> Text -> Quantity -> PriceDirective
price d fromComm toComm qty =
  PriceDirective
    { pdsourcepos = nullsourcepos,
      pddate = d,
      pdcommodity = fromComm,
      pdamount = a toComm qty
    }

defaultOptions :: Lib.Options
defaultOptions = Lib.defaultOptions

calcFixture :: FilePath -> Text -> IO Calc.CgtReport
calcFixture path comm = do
  let opts = defaultOptions {Lib.commodities = [comm]}
  rowsRes <- Lib.readJournalRows path opts
  rows <- either assertFailure pure rowsRes
  either (assertFailure . Calc.formatCalcError) pure (Calc.calculateCommodityCgt comm rows)

mkTradeRow :: Day -> Lib.TradeType -> Text -> Quantity -> Quantity -> Quantity -> CgtRow
mkTradeRow d ty comm qty gross fees =
  Trade
    TradeRow
      { date = d,
        tradeType = ty,
        commodity = comm,
        qty = qty,
        price = if qty /= 0 then gross / qty else 0,
        grossAmount = gross,
        expenses = fees,
        tax = 0,
        balance = 0,
        notes = ""
      }

mkRestructuringRow :: Day -> Text -> Quantity -> Quantity -> CgtRow
mkRestructuringRow d comm oldQ newQ =
  Restructuring
    RestructuringRow
      { date = d,
        commodity = comm,
        oldQty = oldQ,
        newQty = newQ
      }

withHomeDirectory :: FilePath -> IO () -> IO ()
withHomeDirectory tmpDir action = do
  oldHome <- lookupEnv "HOME"
  oldUserProfile <- lookupEnv "USERPROFILE"
  setEnv "HOME" tmpDir
  setEnv "USERPROFILE" tmpDir
  action
    `finally` do
      maybe (unsetEnv "HOME") (setEnv "HOME") oldHome
      maybe (unsetEnv "USERPROFILE") (setEnv "USERPROFILE") oldUserProfile
