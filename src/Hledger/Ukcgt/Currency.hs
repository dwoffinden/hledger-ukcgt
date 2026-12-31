-- | Currency detection and ISO 4217 code normalization helpers.
module Hledger.Ukcgt.Currency
  ( isCurrencyCommodity,
    isSterling,
    targetCurrencyIsoCode,
    currencyCodeAliases,
  )
where

import Data.Char (GeneralCategory (CurrencySymbol), generalCategory, isAsciiUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Hledger.Data.Currency as HC
import Hledger.Data.Types (CommoditySymbol)

-- | ISO 4217 currency codes intentionally excluded from currency auto-filtering
-- because they collide with major UK-traded equities (e.g. @AZN@ = AstraZeneca,
-- FTSE 100, vs. Azerbaijani Manat).
tickerPriorityCurrencyCodes :: Set Text
tickerPriorityCurrencyCodes = Set.fromList ["AZN"]

-- | Uppercase ISO 4217 currency codes from @hledger@ (plus @GBX@) treated as
-- currencies during automatic commodity discovery, minus 'tickerPriorityCurrencyCodes'.
hledgerCurrencyCodes :: Set Text
hledgerCurrencyCodes =
  Set.difference
    ( Set.fromList $
        "GBX"
          : [T.toUpper code | (_, code, _) <- HC.currencies, not (T.null code)]
    )
    tickerPriorityCurrencyCodes

-- | Non-uppercase currency symbols from @hledger@ (e.g. @kr@, @zł@) treated as
-- currencies without colliding with uppercase equity tickers.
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
-- @hledger@'s built-in world currency codes and non-uppercase currency symbols
-- (@kr@, @zł@, ...), and UK pence (@GBX@ / @GBp@). Precious metals (@XAU@, @XAG@, ...)
-- are intentionally not excluded.
isCurrencyCommodity :: Text -> CommoditySymbol -> Bool
isCurrencyCommodity targetCurr comm =
  let stripped = T.strip comm
      upper = T.toUpper stripped
   in T.null stripped
        || stripped == targetCurr
        || upper == T.toUpper targetCurr
        || T.any (\ch -> generalCategory ch == CurrencySymbol) stripped
        || Set.member upper hledgerCurrencyCodes
        || Set.member stripped nonTickerCurrencySymbols

-- | Whether a target currency string denotes Pounds Sterling (@£@ or @GBP@, case-insensitive).
isSterling :: Text -> Bool
isSterling curr =
  let stripped = T.strip curr
   in stripped == "£" || T.toUpper stripped == "GBP"

-- | Normalize a target currency symbol or code (such as @\"£\"@, @\"$\"@, @\"€\"@, or @\"GBP\"@)
-- to a 3-letter ISO 4217 currency code for CSV export formats that require an ISO code.
targetCurrencyIsoCode :: Text -> Text
targetCurrencyIsoCode curr =
  case T.strip curr of
    "" -> "GBP"
    stripped -> maybe (T.toUpper stripped) T.toUpper (HC.currencySymbolToCode stripped)

-- | Candidate commodity symbols for an ISO 4217 currency code when looking up FX @P@
-- directives in a @hledger@ journal (e.g. @\"USD\"@ -> @[\"USD\", \"$\"]@, @\"GBP\"@ -> @[\"GBP\", \"£\"]@).
currencyCodeAliases :: Text -> [Text]
currencyCodeAliases code =
  let upper = T.toUpper (T.strip code)
      syms =
        [ sym
        | (_, c, sym) <- HC.currencies,
          T.toUpper c == upper,
          not (T.null sym)
        ]
   in nubOrd (upper : syms)
