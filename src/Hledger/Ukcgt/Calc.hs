{-# LANGUAGE OverloadedStrings #-}

module Hledger.Ukcgt.Calc
  ( renderTextReport,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Hledger.Ukcgt.Types (CgtRow)

-- | Render a plain-text UK CGT report for a single commodity from chronological 'CgtRow's.
renderTextReport :: Text -> Text -> [CgtRow] -> Either String [Text]
renderTextReport commodity _targetCurrency rows =
  Right
    [ "UK Capital Gains Tax Report (" <> commodity <> ")",
      "Transactions processed: " <> T.pack (show (length rows))
    ]
