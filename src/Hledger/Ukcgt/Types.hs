-- | Core normalized transaction row types extracted from a @hledger@ journal.
module Hledger.Ukcgt.Types
  ( CommodityMeta (..),
    TradeType (..),
    TradeRow (..),
    RestructuringRow (..),
    SpinOffRow (..),
    CgtRow (..),
    cgtRowDate,
    cgtRowCommodity,
    isSpinOffRow,
    rowInvolvedCommodities,
    restructuringFactor,
  )
where

import Data.Text (Text)
import Data.Time (Day)
import Hledger.Data.Types (Quantity)
import Hledger.Ukcgt.Printf ()
import Text.Printf (printf)

-- | Optional security metadata extracted from @hledger@ @commodity@ directive tags
-- (@; isin: ...@, @; market: ...@).
data CommodityMeta = CommodityMeta
  { -- | Uppercased ISIN identifier (e.g. @"IE00BF4RFH31"@), if declared via an @isin:@ tag.
    isin :: Maybe Text,
    -- | Uppercased exchange/market code (e.g. @"LSE"@ or @"US"@), if declared via a @market:@ tag.
    market :: Maybe Text
  }
  deriving (Eq, Show)

-- | Direction of a market acquisition or disposal.
data TradeType = Buy | Sell
  deriving (Show, Eq)

-- | Normalized market acquisition ('Buy') or disposal ('Sell') extracted from a @hledger@ transaction.
data TradeRow = TradeRow
  { -- | Trade date (settlement/execution date recorded in the journal).
    date :: Day,
    -- | Whether shares/units were acquired ('Buy') or disposed of ('Sell').
    tradeType :: TradeType,
    -- | Security or asset symbol (e.g. @"GOOG"@ or @"TOKENG"@).
    commodity :: Text,
    -- | Positive number of shares/units acquired or disposed of.
    qty :: Quantity,
    -- | Pre-fee unit price in the target currency (@grossAmount / qty@).
    price :: Quantity,
    -- | Exact pre-fee gross consideration in the target currency.
    -- Preserves exact @\@\@@ total-cost amounts without division/multiplication rounding loss.
    grossAmount :: Quantity,
    -- | Incidental dealing fees / commissions in the target currency.
    expenses :: Quantity,
    -- | Stamp Duty / SDRT in the target currency.
    tax :: Quantity,
    -- | Running holding balance of 'commodity' after this trade.
    balance :: Quantity,
    -- | Journal transaction description or note.
    notes :: Text
  }
  deriving (Eq)

instance Show TradeRow where
  show tr =
    printf
      ( "TradeRow {date = %s, tradeType = %s, commodity = %s, qty = %.3f, price = %.6f, "
          ++ "grossAmount = %.3f, expenses = %.3f, tax = %.3f, balance = %.3f, notes = %s}"
      )
      (show tr.date)
      (show tr.tradeType)
      (show tr.commodity)
      tr.qty
      tr.price
      tr.grossAmount
      tr.expenses
      tr.tax
      tr.balance
      (show tr.notes)

-- | Normalized stock split or share consolidation extracted from a @hledger@ transaction.
data RestructuringRow = RestructuringRow
  { -- | Effective date of the stock split or consolidation.
    date :: Day,
    -- | Security symbol affected by the split or consolidation.
    commodity :: Text,
    -- | Holding quantity immediately before the restructuring.
    oldQty :: Quantity,
    -- | Holding quantity immediately after the restructuring.
    newQty :: Quantity
  }
  deriving (Eq)

instance Show RestructuringRow where
  show rr =
    printf
      "RestructuringRow {date = %s, commodity = %s, oldQty = %.4f, newQty = %.4f}"
      (show rr.date)
      (show rr.commodity)
      rr.oldQty
      rr.newQty

-- | Normalized corporate spin-off / demerger receipt extracted from a @hledger@ transaction.
data SpinOffRow = SpinOffRow
  { -- | Effective date of the corporate spin-off / demerger.
    date :: Day,
    -- | Child security received in the spin-off (e.g. @"GEHC"@).
    commodity :: Text,
    -- | Parent security from which shares were spun off (e.g. @"GE"@).
    parentCommodity :: Text,
    -- | Quantity of child shares received.
    qty :: Quantity,
    -- | Running holding balance of child shares after this spin-off.
    balance :: Quantity,
    -- | Post-spin-off unit market price of the child security in the target currency (or @0@ if missing).
    childPrice :: Quantity,
    -- | Post-spin-off unit market price of the parent security in the target currency (or @0@ if missing).
    parentPrice :: Quantity,
    -- | Incidental expenses (if any) in the target currency.
    expenses :: Quantity,
    -- | Journal transaction description.
    notes :: Text
  }
  deriving (Eq)

instance Show SpinOffRow where
  show sr =
    printf
      ( "SpinOffRow {date = %s, commodity = %s, parentCommodity = %s, qty = %.6f, "
          ++ "balance = %.6f, childPrice = %.6f, parentPrice = %.6f, expenses = %.3f, notes = %s}"
      )
      (show sr.date)
      (show sr.commodity)
      (show sr.parentCommodity)
      sr.qty
      sr.balance
      sr.childPrice
      sr.parentPrice
      sr.expenses
      (show sr.notes)

-- | Normalized UK CGT event extracted from a @hledger@ transaction.
data CgtRow
  = Trade TradeRow
  | Restructuring RestructuringRow
  | SpinOff SpinOffRow
  deriving (Eq)

instance Show CgtRow where
  show (Trade tr) = show tr
  show (Restructuring rr) = show rr
  show (SpinOff sr) = show sr

-- | Extract the transaction date from any 'CgtRow'.
cgtRowDate :: CgtRow -> Day
cgtRowDate (Trade tr) = tr.date
cgtRowDate (Restructuring rr) = rr.date
cgtRowDate (SpinOff sr) = sr.date

-- | Extract the primary commodity symbol from any 'CgtRow'.
cgtRowCommodity :: CgtRow -> Text
cgtRowCommodity (Trade tr) = tr.commodity
cgtRowCommodity (Restructuring rr) = rr.commodity
cgtRowCommodity (SpinOff sr) = sr.commodity

-- | Whether a 'CgtRow' is a corporate spin-off ('SpinOff').
isSpinOffRow :: CgtRow -> Bool
isSpinOffRow (SpinOff _) = True
isSpinOffRow _ = False

-- | All commodities directly involved in a 'CgtRow' (both parent and child for 'SpinOff').
rowInvolvedCommodities :: CgtRow -> [Text]
rowInvolvedCommodities (SpinOff sr) = [sr.parentCommodity, sr.commodity]
rowInvolvedCommodities row = [cgtRowCommodity row]

-- | Compute the share-count multiplier (@newQty / oldQty@) for a 'RestructuringRow'.
restructuringFactor :: RestructuringRow -> Quantity
restructuringFactor rr =
  if rr.oldQty > 0 then rr.newQty / rr.oldQty else 0
