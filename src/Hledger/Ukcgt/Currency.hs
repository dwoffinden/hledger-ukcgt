-- | Currency detection and ISO 4217 code normalization helpers.
module Hledger.Ukcgt.Currency
  ( isCurrencyCommodity,
    isSterling,
    targetCurrencyIsoCode,
  )
where

import Data.Char (GeneralCategory (CurrencySymbol), generalCategory, isAsciiUpper)
import qualified Data.Currency as DC
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Hledger.Data.Currency as HC
import Hledger.Data.Types (CommoditySymbol)

isoAndHledgerCurrencyCodes :: Set Text
isoAndHledgerCurrencyCodes =
  Set.fromList $
    "GBX"
      : [T.pack (show (DC.alpha c)) | c <- DC.currencies]
      ++ [T.toUpper code | (_, code, _) <- HC.currencies, not (T.null code)]

nonTickerCurrencySymbols :: Set Text
nonTickerCurrencySymbols =
  Set.fromList
    [ sym
    | (_, _, sym) <- HC.currencies,
      not (T.null sym),
      not (T.all isAsciiUpper sym)
    ]

-- | Determine whether a commodity symbol represents a currency (rather than a
-- chargeable investment asset) for automatic commodity discovery.
--
-- Checks the configured target currency, Unicode currency symbols (@£@, @$@, @€@, ...),
-- all ISO 4217 codes from @currency-codes@, @hledger@ currency codes and non-uppercase
-- currency symbols (@kr@, @zł@, ...), and UK pence (@GBX@ / @GBp@).
isCurrencyCommodity :: Text -> CommoditySymbol -> Bool
isCurrencyCommodity targetCurr comm =
  let stripped = T.strip comm
      upper = T.toUpper stripped
   in T.null stripped
        || stripped == targetCurr
        || upper == T.toUpper targetCurr
        || T.any (\ch -> generalCategory ch == CurrencySymbol) stripped
        || Set.member upper isoAndHledgerCurrencyCodes
        || Set.member stripped nonTickerCurrencySymbols

-- | Whether a target currency string denotes Pounds Sterling (@£@ or @GBP@, case-insensitive).
isSterling :: Text -> Bool
isSterling curr =
  let stripped = T.strip curr
   in stripped == "£" || T.toUpper stripped == "GBP"

-- | Normalize a target currency symbol or code (such as @"£"@, @"$"@, @"€"@, or @"GBP"@)
-- to a 3-letter ISO 4217 currency code for CSV export formats that require an ISO code.
targetCurrencyIsoCode :: Text -> Text
targetCurrencyIsoCode curr =
  let stripped = T.strip curr
      upper = T.toUpper stripped
      fromHledgerSymbol =
        listToMaybe
          [ T.toUpper code
          | (_, code, sym) <- HC.currencies,
            not (T.null code),
            sym == stripped
          ]
   in case stripped of
        "" -> "GBP"
        "£" -> "GBP"
        "$" -> "USD"
        "€" -> "EUR"
        "¥" -> "JPY"
        _
          | T.length upper == 3 && T.all isAsciiUpper upper -> upper
          | Just iso <- fromHledgerSymbol -> iso
          | otherwise -> upper
