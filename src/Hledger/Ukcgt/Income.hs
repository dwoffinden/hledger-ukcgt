-- | Opt-in UK tax-year dividend, offshore-fund ERI, interest, and foreign
-- withholding tax extraction and aggregation for Self Assessment (@SA100@ / @SA106@).
module Hledger.Ukcgt.Income
  ( IncomeKind (..),
    IncomeOrigin (..),
    IncomeEntry (..),
    IncomeBucket (..),
    TaxYearIncomeSummary (..),
    isinToOrigin,
    classifyIncomeOrigin,
    extractIncomeEntriesWithWarnings,
    extractIncomeEntries,
    aggregateTaxYearIncome,
  )
where

import qualified Data.Foldable as F
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Hledger.Data.Amount (amountsRaw)
import Hledger.Data.Types
  ( Amount,
    AmountCost (..),
    CommoditySymbol,
    Journal,
    Posting,
    Transaction,
    acommodity,
    acost,
    aquantity,
    jtxns,
    paccount,
    pamount,
    ptags,
    tdate,
    tdescription,
    tpostings,
    ttags,
  )
import Hledger.Data.Valuation (PriceOracle)
import Hledger.Query (Query (Acct), matchesAccount, matchesPosting)
import Hledger.Ukcgt.Calc.Types (EriDetails (..), quantityToRational)
import Hledger.Ukcgt.Cli (Options (..))
import Hledger.Ukcgt.Currency (currencyCodeAliases, targetCurrencyIsoCode)
import Hledger.Ukcgt.TaxYear (TaxYear, taxYearOf)
import Hledger.Ukcgt.Types
  ( CommodityMeta (..),
    Country,
    Isin,
    JournalWarning (..),
    isUkCountry,
    isinCountry,
    isinPrefix,
    mkIsin,
    parseCountry,
  )
import Hledger.Utils.Regex (Regexp, toRegexCI')

-- | Kind of taxable investment income extracted from a journal.
data IncomeKind
  = DividendIncome
  | InterestIncome
  deriving (Show, Eq, Ord)

-- | Tax domicile / origin of a dividend or interest payment for UK Self Assessment:
-- 'UkOrigin' maps to @SA100@, 'ForeignOrigin' maps to @SA106@ by validated ISO 3166-1
-- 'Country', 'OtherForeignOrigin' maps supranational or user-assigned ISIN prefixes
-- (such as Euroclear @"XS"@ or Kosovo @"XK"@) to @SA106@ (@"ZZZ"@ / @"XKX"@), and
-- 'UnclassifiedOrigin' preserves the matched account when no domicile metadata is present.
data IncomeOrigin
  = UkOrigin
  | ForeignOrigin Country
  | OtherForeignOrigin Text
  | UnclassifiedOrigin Text
  deriving (Show, Eq, Ord)

-- | Single extracted dividend or interest entry in target currency.
data IncomeEntry = IncomeEntry
  { date :: Day,
    kind :: IncomeKind,
    origin :: IncomeOrigin,
    account :: Text,
    ticker :: Maybe Text,
    isin :: Maybe Isin,
    grossAmount :: Rational,
    withholdingTax :: Rational,
    description :: Text
  }
  deriving (Show, Eq)

-- | Aggregated income totals for one 'IncomeOrigin' within a UK tax year.
data IncomeBucket = IncomeBucket
  { origin :: IncomeOrigin,
    cashAmount :: Rational,
    eriAmount :: Rational,
    withholdingTax :: Rational,
    count :: Int
  }
  deriving (Show, Eq)

-- | Per-UK-tax-year summary of dividends (cash + ERI), foreign withholding tax, and interest.
data TaxYearIncomeSummary = TaxYearIncomeSummary
  { taxYear :: TaxYear,
    dividendBuckets :: [IncomeBucket],
    interestBuckets :: [IncomeBucket],
    totalUkDividends :: Rational,
    totalForeignDividendsCash :: Rational,
    totalForeignDividendsEri :: Rational,
    totalUnclassifiedDividends :: Rational,
    totalDividends :: Rational,
    totalWithholdingTax :: Rational,
    totalUkInterest :: Rational,
    totalForeignInterest :: Rational,
    totalUnclassifiedInterest :: Rational,
    totalInterest :: Rational
  }
  deriving (Show, Eq)

assetsAcctRegex :: Regexp
assetsAcctRegex = toRegexCI' "^assets(:|$)"

countryToOrigin :: Country -> IncomeOrigin
countryToOrigin c
  | isUkCountry c = UkOrigin
  | otherwise = ForeignOrigin c

-- | Derive UK vs. foreign 'IncomeOrigin' from a validated 'Isin', falling back to
-- 'OtherForeignOrigin' for supranational or user-assigned 2-letter ISIN prefixes
-- (such as Euroclear @"XS"@ or Kosovo @"XK"@).
isinToOrigin :: Isin -> IncomeOrigin
isinToOrigin i =
  case isinCountry i of
    Just c -> countryToOrigin c
    Nothing -> OtherForeignOrigin (isinPrefix i)

lookupTagCI :: [Text] -> [(Text, Text)] -> Maybe Text
lookupTagCI names tags =
  listToMaybe
    [ trimmed
    | (k, v) <- tags,
      T.toLower k `elem` names,
      let trimmed = T.strip v,
      not (T.null trimmed)
    ]

-- | Resolve the UK vs. foreign 'IncomeOrigin' of an income posting using the hierarchy:
--
-- 1. Explicit @; country:@ tag (e.g. @GB@/@UK@ -> 'UkOrigin', @US@ -> 'ForeignOrigin')
-- 2. Explicit @; isin:@ tag (validated ISO 6166 ISIN domicile prefix)
-- 3. @; ticker:@ / @; commodity:@ / @; symbol:@ tag looking up the declared @commodity@ @; isin:@
-- 4. Leaf subaccount suffix (@:uk@ / @:gb@ -> 'UkOrigin'), else @UnclassifiedOrigin account@
classifyIncomeOrigin ::
  Map CommoditySymbol CommodityMeta ->
  Text ->
  [(Text, Text)] ->
  IncomeOrigin
classifyIncomeOrigin metaMap acct tags =
  case lookupTagCI ["country"] tags >>= parseCountry of
    Just c -> countryToOrigin c
    Nothing ->
      case lookupTagCI ["isin"] tags >>= mkIsin of
        Just isinVal -> isinToOrigin isinVal
        Nothing ->
          case lookupTagCI ["ticker", "commodity", "symbol"] tags >>= lookupCommodityIsin of
            Just isinVal -> isinToOrigin isinVal
            Nothing ->
              let leaf = T.toLower (snd (T.breakOnEnd ":" acct))
               in if leaf `elem` ["uk", "gb"]
                    then UkOrigin
                    else UnclassifiedOrigin acct
  where
    lookupCommodityIsin sym =
      Map.lookup sym metaMap >>= (.isin)

convertAmountToTarget ::
  PriceOracle ->
  Day ->
  Text ->
  Text ->
  Amount ->
  Either String Rational
convertAmountToTarget oracle txnDate desc targetCurr amt
  | qty == 0 = Right 0
  | fromSym == targetCurr || fromIso == targetIso = Right qty
  | otherwise =
      case acost amt of
        Just (TotalCost costAmt) ->
          (\v -> abs v * signum qty) <$> convertAmountToTarget oracle txnDate desc targetCurr costAmt
        Just (UnitCost costAmt) ->
          (* qty) . abs <$> convertAmountToTarget oracle txnDate desc targetCurr costAmt
        Nothing ->
          case lookupRate of
            Just rate -> Right (qty * toRational rate)
            Nothing ->
              Left $
                "Missing P exchange rate directive for "
                  ++ T.unpack fromSym
                  ++ " -> "
                  ++ T.unpack targetCurr
                  ++ " on or before "
                  ++ show txnDate
                  ++ " (for income transaction: "
                  ++ T.unpack desc
                  ++ ")"
  where
    qty = quantityToRational (aquantity amt)
    fromSym = T.strip (acommodity amt)
    fromIso = targetCurrencyIsoCode fromSym
    targetIso = targetCurrencyIsoCode targetCurr
    fromAliases = fromSym : currencyCodeAliases fromIso
    toAliases = targetCurr : currencyCodeAliases targetIso
    lookupRate =
      listToMaybe
        [ rate
        | f <- fromAliases,
          t <- toAliases,
          Just (_, rate) <- [oracle (txnDate, f, Just t)],
          rate > 0
        ]

convertPostingToTarget ::
  PriceOracle ->
  Day ->
  Text ->
  Text ->
  Posting ->
  Either String Rational
convertPostingToTarget oracle txnDate desc targetCurr p =
  sum <$> traverse (convertAmountToTarget oracle txnDate desc targetCurr) (amountsRaw (pamount p))

-- | Extract taxable dividend and interest 'IncomeEntry' rows along with any structured
-- 'JournalWarning's (malformed @country:@/@isin:@ tags or unclassified dividend rows).
extractIncomeEntriesWithWarnings ::
  PriceOracle ->
  Options ->
  Map CommoditySymbol CommodityMeta ->
  Journal ->
  Either String ([IncomeEntry], [JournalWarning])
extractIncomeEntriesWithWarnings oracle opts metaMap journal = do
  pairs <- traverse extractTxn (sortOn tdate (jtxns journal))
  pure (concatMap fst pairs, concatMap snd pairs)
  where
    divQuery = Acct opts.dividendsAcctRegex
    intQuery = Acct opts.interestAcctRegex
    whtQuery = Acct opts.withholdingTaxAcctRegex
    assetsQuery = Acct assetsAcctRegex

    extractTxn :: Transaction -> Either String ([IncomeEntry], [JournalWarning])
    extractTxn txn =
      let ps = tpostings txn
          assetPs = filter (matchesAccount assetsQuery . paccount) ps
          passesWrapperFilter = null assetPs || any (matchesPosting opts.accountQuery) assetPs
          matchedPostings =
            [ (kind, p)
            | p <- ps,
              let acct = paccount p,
              kind <-
                if matchesAccount divQuery acct
                  then [DividendIncome]
                  else [InterestIncome | matchesAccount intQuery acct]
            ]
       in if not passesWrapperFilter || null matchedPostings
            then Right ([], [])
            else do
              let txnDate = tdate txn
                  desc = tdescription txn
                  whtPs = filter (matchesAccount whtQuery . paccount) ps
              whtTotal <- sum <$> traverse (convertPostingToTarget oracle txnDate desc opts.targetCurrency) whtPs
              converted <-
                traverse
                  ( \(kind, p) -> do
                      rawAmt <- convertPostingToTarget oracle txnDate desc opts.targetCurrency p
                      pure (kind, p, negate rawAmt)
                  )
                  matchedPostings
              let totalGross = sum [g | (_, _, g) <- converted]
                  nMatched = length converted
                  shareWht g
                    | whtTotal == 0 = 0
                    | nMatched == 1 = whtTotal
                    | totalGross /= 0 = whtTotal * (g / totalGross)
                    | otherwise = whtTotal / fromIntegral nMatched
                  buildOne (kind, p, gross) =
                    let combinedTags = ptags p ++ ttags txn
                        mRawCountry = lookupTagCI ["country"] combinedTags
                        mRawIsin = lookupTagCI ["isin"] combinedTags
                        mTicker = lookupTagCI ["ticker", "commodity", "symbol"] combinedTags
                        mExplicitIsin = mRawIsin >>= mkIsin
                        mIsin = case mExplicitIsin of
                          Just i -> Just i
                          Nothing -> mTicker >>= (\sym -> Map.lookup sym metaMap >>= (.isin))
                        orig = classifyIncomeOrigin metaMap (paccount p) combinedTags
                        badCountryWarns = case mRawCountry of
                          Just rawC | isNothing (parseCountry rawC) -> [MalformedCountryWarning txnDate desc rawC]
                          _ -> []
                        badIsinWarns = case mRawIsin of
                          Just rawI | isNothing (mkIsin rawI) -> [MalformedIsinWarning (Just txnDate) ("'" <> desc <> "'") rawI]
                          _ -> []
                        unclassWarns = case (kind, orig) of
                          (DividendIncome, UnclassifiedOrigin acct) ->
                            [UnclassifiedDividendWarning txnDate desc acct]
                          _ -> []
                        entry =
                          IncomeEntry
                            { date = txnDate,
                              kind = kind,
                              origin = orig,
                              account = paccount p,
                              ticker = mTicker,
                              isin = mIsin,
                              grossAmount = gross,
                              withholdingTax = shareWht gross,
                              description = desc
                            }
                     in (entry, badCountryWarns ++ badIsinWarns ++ unclassWarns)
                  built = [buildOne item | item@(_, _, gross) <- converted, gross /= 0]
              pure (map fst built, concatMap snd built)

-- | Extract taxable dividend and interest 'IncomeEntry' rows from a @hledger@ 'Journal'.
extractIncomeEntries ::
  PriceOracle ->
  Options ->
  Map CommoditySymbol CommodityMeta ->
  Journal ->
  Either String [IncomeEntry]
extractIncomeEntries oracle opts metaMap journal =
  fst <$> extractIncomeEntriesWithWarnings oracle opts metaMap journal

emptyBucket :: IncomeOrigin -> IncomeBucket
emptyBucket orig =
  IncomeBucket
    { origin = orig,
      cashAmount = 0,
      eriAmount = 0,
      withholdingTax = 0,
      count = 0
    }

mergeBucket :: IncomeBucket -> IncomeBucket -> IncomeBucket
mergeBucket a b =
  IncomeBucket
    { origin = a.origin,
      cashAmount = a.cashAmount + b.cashAmount,
      eriAmount = a.eriAmount + b.eriAmount,
      withholdingTax = a.withholdingTax + b.withholdingTax,
      count = a.count + b.count
    }

-- | Aggregate extracted cash 'IncomeEntry' rows and resolved offshore-fund 'EriDetails'
-- into chronological per-UK-tax-year summaries.
aggregateTaxYearIncome :: [IncomeEntry] -> [EriDetails] -> [TaxYearIncomeSummary]
aggregateTaxYearIncome entries eris =
  let addEntry ::
        Map TaxYear (Map IncomeOrigin IncomeBucket, Map IncomeOrigin IncomeBucket) ->
        IncomeEntry ->
        Map TaxYear (Map IncomeOrigin IncomeBucket, Map IncomeOrigin IncomeBucket)
      addEntry acc e =
        let ty = taxYearOf e.date
            bucket =
              (emptyBucket e.origin)
                { cashAmount = e.grossAmount,
                  withholdingTax = e.withholdingTax,
                  count = 1
                }
            upsert (dMap, iMap) = case e.kind of
              DividendIncome -> (Map.insertWith mergeBucket e.origin bucket dMap, iMap)
              InterestIncome -> (dMap, Map.insertWith mergeBucket e.origin bucket iMap)
         in Map.alter (Just . upsert . fromMaybe (Map.empty, Map.empty)) ty acc

      addEri ::
        Map TaxYear (Map IncomeOrigin IncomeBucket, Map IncomeOrigin IncomeBucket) ->
        EriDetails ->
        Map TaxYear (Map IncomeOrigin IncomeBucket, Map IncomeOrigin IncomeBucket)
      addEri acc e =
        let ty = taxYearOf e.distributionDate
            orig = maybe (UnclassifiedOrigin e.commodity) isinToOrigin (mkIsin e.isin)
            bucket =
              (emptyBucket orig)
                { eriAmount = e.totalEri,
                  count = 1
                }
            upsert (dMap, iMap) = (Map.insertWith mergeBucket orig bucket dMap, iMap)
         in Map.alter (Just . upsert . fromMaybe (Map.empty, Map.empty)) ty acc

      byYear = F.foldl' addEri (F.foldl' addEntry Map.empty entries) eris

      buildSummary (ty, (dMap, iMap)) =
        let dBuckets = Map.elems dMap
            iBuckets = Map.elems iMap
            sumWhere predOrig field bs = sum [field b | b <- bs, predOrig b.origin]
            isUk UkOrigin = True
            isUk _ = False
            isForeign (ForeignOrigin _) = True
            isForeign (OtherForeignOrigin _) = True
            isForeign _ = False
            isUnclass (UnclassifiedOrigin _) = True
            isUnclass _ = False
            ukDivs = sumWhere isUk (.cashAmount) dBuckets + sumWhere isUk (.eriAmount) dBuckets
            forDivsCash = sumWhere isForeign (.cashAmount) dBuckets
            forDivsEri = sumWhere isForeign (.eriAmount) dBuckets
            unclassDivs = sumWhere isUnclass (.cashAmount) dBuckets + sumWhere isUnclass (.eriAmount) dBuckets
            totDivs = ukDivs + forDivsCash + forDivsEri + unclassDivs
            totWht = sum [b.withholdingTax | b <- dBuckets] + sum [b.withholdingTax | b <- iBuckets]
            ukInt = sumWhere isUk (.cashAmount) iBuckets
            forInt = sumWhere isForeign (.cashAmount) iBuckets
            unclassInt = sumWhere isUnclass (.cashAmount) iBuckets
            totInt = ukInt + forInt + unclassInt
         in TaxYearIncomeSummary
              { taxYear = ty,
                dividendBuckets = dBuckets,
                interestBuckets = iBuckets,
                totalUkDividends = ukDivs,
                totalForeignDividendsCash = forDivsCash,
                totalForeignDividendsEri = forDivsEri,
                totalUnclassifiedDividends = unclassDivs,
                totalDividends = totDivs,
                totalWithholdingTax = totWht,
                totalUkInterest = ukInt,
                totalForeignInterest = forInt,
                totalUnclassifiedInterest = unclassInt,
                totalInterest = totInt
              }
   in map buildSummary (Map.toAscList byYear)
