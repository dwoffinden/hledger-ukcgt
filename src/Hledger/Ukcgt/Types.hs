{-# LANGUAGE RecordWildCards #-}

module Hledger.Ukcgt.Types
  ( TradeType (..),
    CgtRow (..),
    cgtRowDate,
    cgtRowCommodity,
    restructuringFactor,
  )
where

import Data.Text (Text)
import Data.Time (Day)
import Hledger.Data.Types (Quantity)
import Hledger.Ukcgt.Printf ()
import Text.Printf (printf)

-- | Type of trade (Buy or Sell)
data TradeType = Buy | Sell
  deriving (Show, Eq)

-- | Normalized CGT event extracted from a hledger transaction.
data CgtRow
  = TradeRow
      { trDate :: Day,
        trType :: TradeType,
        trCommodity :: Text,
        trQty :: Quantity,
        trPrice :: Quantity,
        -- | Exact pre-fee gross consideration in the target currency.
        -- Preserves exact '@@' total-cost amounts without division/multiplication rounding loss.
        trGrossAmount :: Quantity,
        trExpenses :: Quantity,
        trTax :: Quantity,
        trBalance :: Quantity,
        trNotes :: Text
      }
  | RestructuringRow
      { rrDate :: Day,
        rrCommodity :: Text,
        rrOldQty :: Quantity,
        rrNewQty :: Quantity
      }
  | SpinOffRow
      { srDate :: Day,
        -- | Child security received in the spin-off (e.g. @"GEHC"@).
        srCommodity :: Text,
        -- | Parent security from which shares were spun off (e.g. @"GE"@).
        srParentCommodity :: Text,
        -- | Quantity of child shares received.
        srQty :: Quantity,
        -- | Running balance of child shares after this spin-off.
        srBalance :: Quantity,
        -- | Post-spin-off unit market price of the child security in the target currency (or 0 if missing).
        srChildPrice :: Quantity,
        -- | Post-spin-off unit market price of the parent security in the target currency (or 0 if missing).
        srParentPrice :: Quantity,
        -- | Incidental expenses (if any) in the target currency.
        srExpenses :: Quantity,
        srNotes :: Text
      }
  deriving (Eq)

instance Show CgtRow where
  show TradeRow {..} =
    printf
      ( "TradeRow {trDate = %s, trType = %s, trCommodity = %s, trQty = %.3f, trPrice = %.6f, "
          ++ "trGrossAmount = %.3f, trExpenses = %.3f, trTax = %.3f, trBalance = %.3f, trNotes = %s}"
      )
      (show trDate)
      (show trType)
      (show trCommodity)
      trQty
      trPrice
      trGrossAmount
      trExpenses
      trTax
      trBalance
      (show trNotes)
  show RestructuringRow {..} =
    printf
      "RestructuringRow {rrDate = %s, rrCommodity = %s, rrOldQty = %.4f, rrNewQty = %.4f}"
      (show rrDate)
      (show rrCommodity)
      rrOldQty
      rrNewQty
  show SpinOffRow {..} =
    printf
      ( "SpinOffRow {srDate = %s, srCommodity = %s, srParentCommodity = %s, srQty = %.6f, "
          ++ "srBalance = %.6f, srChildPrice = %.6f, srParentPrice = %.6f, srExpenses = %.3f, srNotes = %s}"
      )
      (show srDate)
      (show srCommodity)
      (show srParentCommodity)
      srQty
      srBalance
      srChildPrice
      srParentPrice
      srExpenses
      (show srNotes)

-- | Extract the transaction date from any 'CgtRow'.
cgtRowDate :: CgtRow -> Day
cgtRowDate TradeRow {..} = trDate
cgtRowDate RestructuringRow {..} = rrDate
cgtRowDate SpinOffRow {..} = srDate

-- | Extract the primary commodity symbol from any 'CgtRow'.
cgtRowCommodity :: CgtRow -> Text
cgtRowCommodity TradeRow {..} = trCommodity
cgtRowCommodity RestructuringRow {..} = rrCommodity
cgtRowCommodity SpinOffRow {..} = srCommodity

-- | Compute the share-count multiplier from old and new quantities.
restructuringFactor :: CgtRow -> Quantity
restructuringFactor (RestructuringRow {..}) = if rrOldQty > 0 then rrNewQty / rrOldQty else 0
restructuringFactor (TradeRow {}) = 1
restructuringFactor (SpinOffRow {}) = 1
