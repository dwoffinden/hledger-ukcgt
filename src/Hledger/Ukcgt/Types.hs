-- | Core normalized transaction row types extracted from a @hledger@ journal.
module Hledger.Ukcgt.Types
  ( Country,
    countryAlpha2,
    parseCountry,
    isUkCountry,
    toHmrcCountryCode,
    formatHmrcCountry,
    formatOtherHmrcCountry,
    Isin,
    unIsin,
    mkIsin,
    isinPrefix,
    isinCountry,
    Market (..),
    mkMarket,
    formatMarket,
    CommodityMeta (..),
    JournalWarning (..),
    formatJournalWarning,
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

import Country (Country)
import qualified Country
import Country.Identifier (unitedKingdomOfGreatBritainAndNorthernIreland)
import Data.Char (digitToInt, isAsciiUpper, isDigit, ord)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Hledger.Data.Types (Quantity)
import Hledger.Ukcgt.Printf ()
import Text.Printf (printf)

-- | Render a validated ISO 3166-1 'Country' as its uppercase 2-letter alpha-2 code (e.g. @"GB"@, @"US"@).
countryAlpha2 :: Country -> Text
countryAlpha2 = Country.alphaTwoUpper

-- | Parse a 2-letter ISO 3166-1 alpha-2 country code (case-insensitive,
-- normalising @"UK"@ to 'unitedKingdomOfGreatBritainAndNorthernIreland') into a validated 'Country'.
parseCountry :: Text -> Maybe Country
parseCountry raw =
  case T.toUpper (T.strip raw) of
    "UK" -> Just unitedKingdomOfGreatBritainAndNorthernIreland
    code -> Country.decodeAlphaTwo code

-- | Whether a 'Country' represents the United Kingdom ('unitedKingdomOfGreatBritainAndNorthernIreland').
isUkCountry :: Country -> Bool
isUkCountry = (== unitedKingdomOfGreatBritainAndNorthernIreland)

-- | Map a validated ISO 3166-1 'Country' to HMRC's 3-letter @SA106@ country code
-- ('Country.alphaThreeUpper', e.g. @"IRL"@, @"USA"@, @"LUX"@).
toHmrcCountryCode :: Country -> Text
toHmrcCountryCode = Country.alphaThreeUpper

-- | Render a validated 'Country' for @SA106@ tables as @"AAA (AA)"@ (e.g. @"IRL (IE)"@, @"USA (US)"@).
formatHmrcCountry :: Country -> Text
formatHmrcCountry c =
  toHmrcCountryCode c <> " (" <> countryAlpha2 c <> ")"

-- | Render a non-ISO-3166-1 2-letter ISIN prefix (such as Euroclear @"XS"@, @"EU"@,
-- or user-assigned Kosovo @"XK"@) for @SA106@ tables as @"XKX (XK)"@ or @"ZZZ (AA)"@.
formatOtherHmrcCountry :: Text -> Text
formatOtherHmrcCountry rawPrefix =
  let prefix = T.toUpper (T.strip rawPrefix)
      hmrc = if prefix == "XK" then "XKX" else "ZZZ"
   in hmrc <> " (" <> prefix <> ")"

-- | Validated 12-character ISO 6166 International Securities Identification Number (ISIN)
-- with verified Luhn check digit (e.g. @"IE00BF4RFH31"@).
newtype Isin = Isin Text
  deriving (Eq, Ord, Show)

-- | Unwrap a validated 'Isin' as uppercase 12-character 'Text'.
unIsin :: Isin -> Text
unIsin (Isin s) = s

-- | Smart constructor for 'Isin': validates length 12, 2-letter ISO country prefix,
-- 9 alphanumeric NSIN characters, trailing digit, and ISO 6166 Luhn check digit.
mkIsin :: Text -> Maybe Isin
mkIsin raw =
  let s = T.toUpper (T.strip raw)
      chars = T.unpack s
   in case chars of
        [c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12]
          | isAsciiUpper c1
              && isAsciiUpper c2
              && all (\c -> isAsciiUpper c || isDigit c) [c3, c4, c5, c6, c7, c8, c9, c10, c11]
              && isDigit c12
              && validIsinLuhn chars ->
              Just (Isin s)
        _ -> Nothing

validIsinLuhn :: [Char] -> Bool
validIsinLuhn chars =
  let toDigits c
        | isDigit c = [digitToInt c]
        | otherwise =
            let n = ord c - ord 'A' + 10
             in [n `div` 10, n `mod` 10]
      digitsRev = reverse (concatMap toDigits chars)
      step i d
        | odd (i :: Int) =
            let doubled = d * 2
             in if doubled > 9 then doubled - 9 else doubled
        | otherwise = d
   in sum (zipWith step [0 ..] digitsRev) `mod` 10 == 0

-- | Extract the raw 2-letter uppercase prefix of a validated 'Isin' (e.g. @"IE"@ or @"XS"@).
isinPrefix :: Isin -> Text
isinPrefix (Isin s) = T.take 2 s

-- | Resolve the ISO 3166-1 issuer domicile 'Country' of a validated 'Isin', returning
-- 'Nothing' for supranational or user-assigned ISIN prefixes (such as Euroclear @"XS"@,
-- @"EU"@, or Kosovo @"XK"@).
isinCountry :: Isin -> Maybe Country
isinCountry = Country.decodeAlphaTwo . isinPrefix

-- | Listing exchange / market code parsed from a @; market:@ commodity directive tag.
data Market
  = MarketLse
  | MarketUs
  | MarketOther Text
  deriving (Eq, Ord, Show)

-- | Smart constructor for 'Market'.
mkMarket :: Text -> Maybe Market
mkMarket raw =
  case T.toUpper (T.strip raw) of
    "" -> Nothing
    "LSE" -> Just MarketLse
    "US" -> Just MarketUs
    other -> Just (MarketOther other)

-- | Render a 'Market' code as uppercase text (e.g. @"LSE"@ or @"US"@).
formatMarket :: Market -> Text
formatMarket MarketLse = "LSE"
formatMarket MarketUs = "US"
formatMarket (MarketOther m) = m

-- | Optional security metadata extracted from @hledger@ @commodity@ directive tags
-- (@; isin: ...@, @; market: ...@).
data CommodityMeta = CommodityMeta
  { -- | Validated ISO 6166 ISIN identifier (e.g. @"IE00BF4RFH31"@), if declared via an @isin:@ tag.
    isin :: Maybe Isin,
    -- | Listing exchange/market (e.g. 'MarketLse' or 'MarketUs'), if declared via a @market:@ tag.
    market :: Maybe Market
  }
  deriving (Eq, Show)

-- | Structured journal validation warning surfaced in @-o text@ reports (or on @stderr@
-- for piped external calculator formats) and promoted to a non-zero exit under @--strict@.
data JournalWarning
  = -- | Invalid @; isin:@ tag (optional date, commodity/description context, raw tag value).
    MalformedIsinWarning (Maybe Day) Text Text
  | -- | Invalid @; country:@ tag on an income transaction (date, description, raw tag value).
    MalformedCountryWarning Day Text Text
  | -- | Missing @P@ FX or market-price directive (date, symbol/currency, target currency, description).
    MissingPriceWarning Day Text Text Text
  | -- | Dividend under @--income@ without domicile metadata (date, description, account).
    UnclassifiedDividendWarning Day Text Text
  | -- | Strict-mode warning: active non-currency commodity has no @; isin:@ directive tag.
    MissingCommodityIsinWarning Text
  | -- | Strict-mode warning: offshore (@IE@/@LU@) ISIN not present in any loaded ERI table.
    OffshoreIsinMissingEriWarning Text Isin
  deriving (Eq, Ord, Show)

-- | Render a 'JournalWarning' as a concise human-readable message.
formatJournalWarning :: JournalWarning -> Text
formatJournalWarning (MalformedIsinWarning mDay ctx rawVal) =
  let datePrefix = maybe "" (\d -> T.pack (show d) <> " ") mDay
   in datePrefix
        <> "Malformed isin tag '"
        <> rawVal
        <> "' on "
        <> ctx
        <> " (expected 12-character ISO 6166 ISIN with valid check digit)."
formatJournalWarning (MalformedCountryWarning d desc rawVal) =
  T.pack (show d)
    <> " Malformed country tag '"
    <> rawVal
    <> "' on '"
    <> desc
    <> "' (expected 2-letter ISO 3166-1 alpha-2 code, e.g. GB, US, IE)."
formatJournalWarning (MissingPriceWarning d sym targetCurr desc) =
  T.pack (show d)
    <> " Missing P price directive for "
    <> sym
    <> " -> "
    <> targetCurr
    <> " on '"
    <> desc
    <> "' (defaulted to "
    <> targetCurr
    <> "0)."
formatJournalWarning (UnclassifiedDividendWarning d desc acct) =
  T.pack (show d)
    <> " Unclassified dividend '"
    <> desc
    <> "' ("
    <> acct
    <> "): add '; isin:...', '; ticker:...', or '; country:...' for UK/foreign SA106 classification."
formatJournalWarning (MissingCommodityIsinWarning comm) =
  "Commodity "
    <> comm
    <> " has no '; isin:' tag on its commodity directive."
formatJournalWarning (OffshoreIsinMissingEriWarning comm isinVal) =
  "Offshore commodity "
    <> comm
    <> " ("
    <> unIsin isinVal
    <> ") was not found in any loaded ERI CSV table."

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
