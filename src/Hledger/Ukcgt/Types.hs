{-# LANGUAGE RecordWildCards #-}

module Hledger.Ukcgt.Types
  ( TradeType (..),
    CgtRow (..),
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

-- | Compute the share-count multiplier from old and new quantities.
restructuringFactor :: CgtRow -> Quantity
restructuringFactor (RestructuringRow {..}) = if rrOldQty > 0 then rrNewQty / rrOldQty else 0
restructuringFactor (TradeRow {}) = 1
