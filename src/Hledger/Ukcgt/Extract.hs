{-# LANGUAGE CPP #-}

-- | Extract normalized 'CgtRow' events (acquisitions, disposals, splits/consolidations,
-- and corporate spin-offs) from a parsed @hledger@ 'Journal'.
module Hledger.Ukcgt.Extract
  ( ExtractedPortfolio (..),
    resolveCommodities,
    expandSpinOffFamilies,
    extractCommodityMeta,
    extractLatestPrices,
    extractJournalPortfolioWithEri,
    extractJournalPortfolioData,
    extractJournalPortfolioWithPrices,
    extractJournalPortfolio,
    extractJournalRows,
    readJournalPortfolioData,
    readJournalPortfolioWithPrices,
    readJournalPortfolio,
    readJournalRows,
    processTxn,
    processTxnStep,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Monad.Trans.Except (runExceptT)
import Country.Identifier (ireland, luxembourg)
import Data.Bifunctor (second)
import Data.Containers.ListUtils (nubOrd)
import Data.Decimal (roundTo)
import Data.Either (fromRight)
import qualified Data.Foldable as F
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, addDays)
import Hledger.Data.Amount (amountsRaw)
import Hledger.Data.Journal (journalPostingsAddAccountTags)
import Hledger.Data.Types
  ( Amount,
    AmountCost (..),
    CommoditySymbol,
    Journal,
    Posting,
    Quantity,
    Transaction,
    acommodity,
    acost,
    aquantity,
    jdeclaredcommoditytags,
    jpricedirectives,
    jtxns,
    paccount,
    pamount,
    pdamount,
    pdcommodity,
    pddate,
    ptags,
    tdate,
    tdescription,
    tpostings,
    ttags,
  )
import Hledger.Data.Valuation (PriceOracle, journalPriceOracle)
import Hledger.Query (Query (Acct), matchesAccount, matchesPosting)
import Hledger.Read (readJournalFile)
import Hledger.Read.InputOptions (definputopts)
import Hledger.Ukcgt.Calc.Types (MarketValuation (..))
import Hledger.Ukcgt.Cli
  ( Options (..),
    defaultIncomeOrEquityRegex,
    defaultSplitsRegex,
  )
import Hledger.Ukcgt.Currency (isCurrencyCommodity)
import Hledger.Ukcgt.Eri
  ( EriRecord (..),
    ResolvedEri,
    loadEriFiles,
    resolveEriRecords,
  )
import Hledger.Ukcgt.Income (IncomeEntry, extractIncomeEntriesWithWarnings)
import Hledger.Ukcgt.Types
  ( CgtRow (..),
    CommodityMeta (..),
    JournalWarning (..),
    RestructuringRow (..),
    SpinOffRow (..),
    TradeRow (..),
    TradeType (..),
    isinCountry,
    mkIsin,
    mkMarket,
    unIsin,
  )
#if MIN_VERSION_hledger_lib(2,0,0)
import Hledger.Data.Types
  ( AccountType (Gain),
    acostbasis,
    cbCost,
    jaccounttypes,
  )
#endif

-- | Per-unit lot cost basis (@{...}@) on @hledger-lib >= 2.0@ ('Nothing' on @1.x@).
amountLotUnitBasis :: Amount -> Maybe Amount
#if MIN_VERSION_hledger_lib(2,0,0)
amountLotUnitBasis amt = acostbasis amt >>= cbCost
#else
amountLotUnitBasis _ = Nothing
#endif

-- | Whether a journal classifies @acct@ as a realised capital-gain account (@Gain@, @type: G@)
-- on @hledger-lib >= 2.0@.
isJournalGainAccount :: Journal -> Text -> Bool
#if MIN_VERSION_hledger_lib(2,0,0)
isJournalGainAccount journal acct = Map.lookup acct (jaccounttypes journal) == Just Gain
#else
isJournalGainAccount _ _ = False
#endif

hasGainTypeTag :: Posting -> Bool
hasGainTypeTag p =
  any
    (\(k, v) -> T.toLower (T.strip k) == "type" && T.toLower (T.strip v) `elem` ["g", "gain"])
    (ptags p)

-- | Extracted portfolio data from a @hledger@ 'Journal': resolved target commodities,
-- chronological CGT events, latest @P@-directive valuations, declared @commodity@
-- directive metadata (@isin:@, @market:@), resolved offshore-fund ERI entries,
-- optional income entries, and any structured 'JournalWarning's.
data ExtractedPortfolio = ExtractedPortfolio
  { resolvedCommodities :: [CommoditySymbol],
    rows :: [CgtRow],
    valuations :: Map CommoditySymbol MarketValuation,
    commodityMeta :: Map CommoditySymbol CommodityMeta,
    resolvedEris :: [ResolvedEri],
    incomeEntries :: [IncomeEntry],
    warnings :: [JournalWarning]
  }
  deriving (Eq, Show)

amountHasCommodity :: CommoditySymbol -> Amount -> Bool
amountHasCommodity comm amt = acommodity amt == comm

postingAmounts :: Posting -> [Amount]
postingAmounts = amountsRaw . pamount

findSpinOffTag :: [(Text, Text)] -> Maybe CommoditySymbol
findSpinOffTag tags =
  listToMaybe
    [ trimmed
    | (k, v) <- tags,
      T.toLower k `elem` ["spinoff", "spinoff-from", "spin-off"],
      let trimmed = T.strip v,
      not (T.null trimmed)
    ]

extractSplitsSubaccount :: Text -> Maybe CommoditySymbol
extractSplitsSubaccount acct = do
  let prefix = "equity:splits:"
  guard (prefix `T.isPrefixOf` T.toLower acct)
  let suffix = T.strip (T.drop (T.length prefix) acct)
  guard (not (T.null suffix))
  pure suffix

detectSpinOffParent :: Bool -> Transaction -> [Posting] -> CommoditySymbol -> Maybe CommoditySymbol
detectSpinOffParent isSplit txn commPostings comm =
  findSpinOffTag (concatMap ptags commPostings)
    <|> findSpinOffTag (ttags txn)
    <|> do
      guard isSplit
      listToMaybe
        [ sub
        | p <- tpostings txn,
          Just sub <- [extractSplitsSubaccount (paccount p)],
          sub /= comm
        ]

-- | Discover all @(childCommodity, parentCommodity)@ spin-off pairs present in a transaction.
txnSpinOffEdges ::
  Options ->
  (CommoditySymbol -> Bool) ->
  Transaction ->
  [(CommoditySymbol, CommoditySymbol)]
txnSpinOffEdges opts includeComm txn =
  let isSplit = any (matchesAccount (Acct defaultSplitsRegex) . paccount) (tpostings txn)
      matched = filter (matchesPosting opts.accountQuery) (tpostings txn)
      syms =
        nubOrd
          [ sym
          | p <- matched,
            amt <- postingAmounts p,
            let sym = acommodity amt,
            includeComm sym
          ]
   in [ (sym, parent)
      | sym <- syms,
        let commPs = filter (any (amountHasCommodity sym) . postingAmounts) matched,
        Just parent <- [detectSpinOffParent isSplit txn commPs sym]
      ]

-- | Resolve the target commodities to calculate for a 'Journal':
-- returns explicit @-c@ symbols (deduplicated in CLI order) if given,
-- or auto-discovers all non-currency commodities on postings matching @accountQuery@
-- (including any commodity tagged with @; isin:@ or @; market:@ on its @commodity@
-- directive, even if its ticker collides with an ISO-4217 currency code like @AZN@).
resolveCommodities :: Options -> Journal -> [CommoditySymbol]
resolveCommodities opts rawJournal =
  let journal = journalPostingsAddAccountTags rawJournal
      requested = nubOrd [c | c <- opts.commodities, not (T.null c)]
      taggedSecurities = Map.keysSet (extractCommodityMeta journal)
      isSecurity sym =
        Set.member sym taggedSecurities
          || not (isCurrencyCommodity opts.targetCurrency sym)
   in if not (null requested)
        then requested
        else
          Set.toAscList $
            Set.fromList
              [ sym
              | txn <- jtxns journal,
                p <- tpostings txn,
                matchesPosting opts.accountQuery p,
                amt <- postingAmounts p,
                let sym = acommodity amt,
                isSecurity sym
              ]

-- | Expand a set of target commodities with any connected spin-off parents/siblings
-- so single-commodity queries (e.g. @-c GEV@) still have the parent S104 pool history.
expandSpinOffFamilies :: Options -> Journal -> [CommoditySymbol] -> [CommoditySymbol]
expandSpinOffFamilies opts journal startComms
  | null startComms = []
  | Map.null adjMap = startComms
  | otherwise =
      let reachable = bfs Set.empty startComms
       in nubOrd (startComms ++ Set.toAscList reachable)
  where
    taggedSecurities = Map.keysSet (extractCommodityMeta journal)
    isNonCurrency sym =
      Set.member sym taggedSecurities
        || not (isCurrencyCommodity opts.targetCurrency sym)
    edges = concatMap (txnSpinOffEdges opts isNonCurrency) (jtxns journal)
    adjMap :: Map CommoditySymbol (Set CommoditySymbol)
    adjMap =
      F.foldl'
        ( \m (a, b) ->
            Map.insertWith Set.union a (Set.singleton b) $
              Map.insertWith Set.union b (Set.singleton a) m
        )
        Map.empty
        edges
    bfs visited [] = visited
    bfs visited (x : xs)
      | Set.member x visited = bfs visited xs
      | otherwise =
          let neighbors = Set.toList (Map.findWithDefault Set.empty x adjMap)
           in bfs (Set.insert x visited) (neighbors ++ xs)

-- | Extract resolved target commodities and chronological 'CgtRow's from a parsed 'Journal'.
--
-- | Look up the latest @P@ market price (converted to @opts.targetCurrency@) for each
-- commodity in @comms@, omitting commodities without @P@ directives or whose latest @P@
-- directive predates a subsequent stock split or consolidation.
extractLatestPrices ::
  PriceOracle ->
  Options ->
  Journal ->
  [CommoditySymbol] ->
  [CgtRow] ->
  Map CommoditySymbol MarketValuation
extractLatestPrices oracle opts journal comms rows =
  Map.fromList
    [ (comm, val)
    | comm <- comms,
      Just val <- [lookupComm comm]
    ]
  where
    pds = jpricedirectives journal
    allPriceDays = map pddate pds
    lookupComm comm = do
      let commDays =
            [ pddate pd
            | pd <- pds,
              pdcommodity pd == comm || acommodity (pdamount pd) == comm
            ]
      guard (not (null commDays))
      let latestCommDay = maximum commDays
          restructDays = [rr.date | Restructuring rr <- rows, rr.commodity == comm]
      guard (all (<= latestCommDay) restructDays)
      let queryDay = maximum (latestCommDay : allPriceDays)
      (_, rate) <- oracle (queryDay, comm, Just opts.targetCurrency)
      guard (rate > 0)
      pure
        MarketValuation
          { priceDate = latestCommDay,
            unitPrice = toRational rate
          }

-- | Extract @isin:@ and @market:@ metadata tags from declared @commodity@ directives
-- in a parsed @hledger@ 'Journal', returning any 'MalformedIsinWarning's.
extractCommodityMetaWithWarnings :: Journal -> (Map CommoditySymbol CommodityMeta, [JournalWarning])
extractCommodityMetaWithWarnings journal =
  Map.foldlWithKey' step (Map.empty, []) (jdeclaredcommoditytags journal)
  where
    findTag name tags =
      listToMaybe
        [ trimmed
        | (k, v) <- tags,
          T.toLower k == name,
          let trimmed = T.strip v,
          not (T.null trimmed)
        ]
    step (metaAcc, warnAcc) comm tags =
      let mRawIsin = findTag "isin" tags
          mIsin = mRawIsin >>= mkIsin
          mMarket = findTag "market" tags >>= mkMarket
          isinWarns = case mRawIsin of
            Just rawI | isNothing mIsin -> [MalformedIsinWarning Nothing ("commodity " <> comm) rawI]
            _ -> []
          metaAcc' =
            if isJust mIsin || isJust mMarket
              then Map.insert comm CommodityMeta {isin = mIsin, market = mMarket} metaAcc
              else metaAcc
       in (metaAcc', warnAcc ++ isinWarns)

-- | Extract @isin:@ and @market:@ metadata tags from declared @commodity@ directives
-- in a parsed @hledger@ 'Journal' (case-insensitive tag names, validated values).
extractCommodityMeta :: Journal -> Map CommoditySymbol CommodityMeta
extractCommodityMeta = fst . extractCommodityMetaWithWarnings

-- | Coalesce consecutive same-day 'Restructuring' rows for the same commodity
-- (e.g. Trading 212's two-row @Stock split close@ / @Stock split open@ pair
-- where the first entry zeroes the pre-split holding and the second opens the
-- post-split holding).
coalesceRestructurings :: [CgtRow] -> [CgtRow]
coalesceRestructurings [] = []
coalesceRestructurings (Restructuring r1 : rest) =
  case extractMatching r1 rest of
    Just (r2, rest') -> coalesceRestructurings (Restructuring r1 {newQty = r2.newQty} : rest')
    Nothing -> Restructuring r1 : coalesceRestructurings rest
  where
    extractMatching _ [] = Nothing
    extractMatching target (Restructuring r2 : xs)
      | r2.date == target.date
          && r2.commodity == target.commodity
          && target.newQty == r2.oldQty =
          Just (r2, xs)
    extractMatching target (x : xs)
      | rowDate x == target.date && rowCommodity x /= target.commodity =
          second (x :) <$> extractMatching target xs
      | otherwise = Nothing
    rowDate (Trade r) = r.date
    rowDate (Restructuring r) = r.date
    rowDate (SpinOff r) = r.date
    rowCommodity (Trade r) = r.commodity
    rowCommodity (Restructuring r) = r.commodity
    rowCommodity (SpinOff r) = r.commodity
coalesceRestructurings (x : xs) = x : coalesceRestructurings xs

-- | Extract resolved target commodities, chronological 'CgtRow's, latest @P@-directive
-- 'MarketValuation's, declared @commodity@ directive metadata, and resolved ERI entries
-- from a parsed @hledger@ 'Journal' and parsed 'EriRecord's.
--
-- Note: we pass @False@ to 'journalPriceOracle' so @hledger@ uses only explicit @P@
-- market-price directives rather than inferring market prices from historical @\@@ / @\@\@@
-- trade costs (whose shorter 1-hop graph path would otherwise shadow newer 2-hop USD @P@
-- directives across currency conversions or pre-consolidation trades).
extractJournalPortfolioWithEri :: Options -> [EriRecord] -> Journal -> ExtractedPortfolio
extractJournalPortfolioWithEri opts eriRecords rawJournal =
  let journal = journalPostingsAddAccountTags rawJournal
      resolvedComms = resolveCommodities opts journal
      extractionComms = expandSpinOffFamilies opts journal resolvedComms
      optsExtraction = opts {commodities = extractionComms}
      oracle = journalPriceOracle False journal
      isGainAcct = isJournalGainAccount journal
      relevantTxns = sortOn tdate (jtxns journal)
      step (bals, revAcc, revWarns) txn =
        let (bals', newRows, newWarns) = processTxnStepWithGainCheck isGainAcct oracle optsExtraction bals txn
         in (bals', reverse newRows ++ revAcc, reverse newWarns ++ revWarns)
      (_, revRows, revTxnWarns) =
        if null resolvedComms
          then (Map.empty, [], [])
          else F.foldl' step (Map.empty, [], []) relevantTxns
      rows = coalesceRestructurings (reverse revRows)
      valuations = extractLatestPrices oracle opts journal resolvedComms rows
      (commodityMeta, metaWarns) = extractCommodityMetaWithWarnings journal
      resolvedEris =
        resolveEriRecords oracle opts.targetCurrency commodityMeta extractionComms eriRecords
      eriIsinSet = Set.fromList [r.isin | r <- eriRecords]
      strictWarns
        | not opts.strictMode = []
        | otherwise =
            [ MissingCommodityIsinWarning comm
            | comm <- resolvedComms,
              isNothing (Map.lookup comm commodityMeta >>= (.isin))
            ]
              ++ [ OffshoreIsinMissingEriWarning comm isinVal
                 | not (null eriRecords),
                   comm <- resolvedComms,
                   Just isinVal <- [Map.lookup comm commodityMeta >>= (.isin)],
                   isinCountry isinVal `elem` [Just ireland, Just luxembourg],
                   not (Set.member (unIsin isinVal) eriIsinSet)
                 ]
      allWarns = nubOrd (metaWarns ++ reverse revTxnWarns ++ strictWarns)
   in ExtractedPortfolio
        { resolvedCommodities = resolvedComms,
          rows = rows,
          valuations = valuations,
          commodityMeta = commodityMeta,
          resolvedEris = resolvedEris,
          incomeEntries = [],
          warnings = allWarns
        }

-- | Extract resolved target commodities, chronological 'CgtRow's, latest @P@-directive
-- 'MarketValuation's, and declared @commodity@ directive metadata (without ERI records).
extractJournalPortfolioData :: Options -> Journal -> ExtractedPortfolio
extractJournalPortfolioData opts = extractJournalPortfolioWithEri opts []

-- | Extract resolved target commodities, chronological 'CgtRow's, and latest @P@-directive
-- 'MarketValuation's from a parsed @hledger@ 'Journal'.
extractJournalPortfolioWithPrices ::
  Options ->
  Journal ->
  ([CommoditySymbol], [CgtRow], Map CommoditySymbol MarketValuation)
extractJournalPortfolioWithPrices opts rawJournal =
  let ep = extractJournalPortfolioData opts rawJournal
   in (ep.resolvedCommodities, ep.rows, ep.valuations)

-- | Extract resolved target commodities and chronological 'CgtRow's from a parsed @hledger@ 'Journal'.
extractJournalPortfolio :: Options -> Journal -> ([CommoditySymbol], [CgtRow])
extractJournalPortfolio opts rawJournal =
  let (comms, rows, _) = extractJournalPortfolioWithPrices opts rawJournal
   in (comms, rows)

-- | Extract chronological 'CgtRow's from a parsed @hledger@ 'Journal'.
--
-- Note: when @opts.commodities@ selects a security involved in a corporate spin-off,
-- the returned list also includes ancestor/sibling rows required to compute the parent
-- Section 104 pool cost basis. Use 'extractJournalPortfolio' to obtain both the resolved
-- target commodities and the extracted rows.
extractJournalRows :: Options -> Journal -> [CgtRow]
extractJournalRows opts rawJournal = snd (extractJournalPortfolio opts rawJournal)

-- | Read a journal file from disk (and any configured @--eri-file@ CSVs) and extract
-- resolved commodities, chronological 'CgtRow's, valuations, metadata, and ERI events.
readJournalPortfolioData :: FilePath -> Options -> IO (Either String ExtractedPortfolio)
readJournalPortfolioData journalPath opts = do
  eriRes <- loadEriFiles opts.eriFiles
  case eriRes of
    Left err -> pure (Left err)
    Right eriRecords -> do
      jRes <- runExceptT $ readJournalFile definputopts journalPath
      pure $ do
        rawJournal <- jRes
        let basePortfolio = extractJournalPortfolioWithEri opts eriRecords rawJournal
        if opts.includeIncome
          then do
            let journal = journalPostingsAddAccountTags rawJournal
                oracle = journalPriceOracle False journal
            (incEntries, incWarns) <- extractIncomeEntriesWithWarnings oracle opts basePortfolio.commodityMeta journal
            Right
              basePortfolio
                { incomeEntries = incEntries,
                  warnings = nubOrd (basePortfolio.warnings ++ incWarns)
                }
          else Right basePortfolio

-- | Read a journal file from disk and extract resolved commodities, chronological 'CgtRow's,
-- and latest @P@-directive 'MarketValuation's.
readJournalPortfolioWithPrices ::
  FilePath ->
  Options ->
  IO (Either String ([CommoditySymbol], [CgtRow], Map CommoditySymbol MarketValuation))
readJournalPortfolioWithPrices journalPath opts =
  fmap (\ep -> (ep.resolvedCommodities, ep.rows, ep.valuations)) <$> readJournalPortfolioData journalPath opts

-- | Read a journal file from disk and extract resolved commodities + chronological 'CgtRow's.
readJournalPortfolio :: FilePath -> Options -> IO (Either String ([CommoditySymbol], [CgtRow]))
readJournalPortfolio journalPath opts =
  fmap (\(comms, rows, _) -> (comms, rows)) <$> readJournalPortfolioWithPrices journalPath opts

-- | Read a journal file from disk and extract chronological 'CgtRow's.
-- See 'extractJournalRows' regarding spin-off ancestor expansion.
readJournalRows :: FilePath -> Options -> IO (Either String [CgtRow])
readJournalRows journalPath opts = fmap snd <$> readJournalPortfolio journalPath opts

data PendingLeg
  = PendingRestruct CommoditySymbol Quantity Quantity
  | PendingSpinOff CommoditySymbol CommoditySymbol Quantity Quantity Quantity Quantity
  | PendingGrant CommoditySymbol Quantity Quantity Quantity Quantity
  | PendingBuy CommoditySymbol Quantity (Maybe Quantity) Quantity Quantity
  | PendingSell CommoditySymbol Quantity (Maybe Quantity) Quantity Quantity

legWeight :: PendingLeg -> Maybe Quantity
legWeight PendingRestruct {} = Nothing
legWeight (PendingSpinOff _ _ qty childPrice _ _) = Just (qty * childPrice)
legWeight (PendingGrant _ _ _ gross _) = Just gross
legWeight (PendingBuy _ _ _ totalVal _) = Just totalVal
legWeight (PendingSell _ _ _ totalVal _) = Just totalVal

isBuyLeg :: PendingLeg -> Bool
isBuyLeg PendingGrant {} = True
isBuyLeg PendingBuy {} = True
isBuyLeg _ = False

-- | Apportion a non-negative fee or tax total pro-rata across positive weights,
-- assigning any sub-8dp rounding remainder to the final leg so the sum is exact.
apportionAmount :: Quantity -> [Quantity] -> [Quantity]
apportionAmount _ [] = []
apportionAmount total weights
  | total == 0 = replicate (length weights) 0
  | otherwise =
      let totalWeight = toRational (sum weights)
          n = toInteger (length weights)
          initWeights = take (length weights - 1) weights
          shares =
            [ roundTo 8 $
                fromRational $
                  if totalWeight > 0
                    then toRational total * (toRational w / totalWeight)
                    else toRational total / fromInteger n
            | w <- initWeights
            ]
       in shares ++ [total - sum shares]

-- | Look up post-spin-off market prices (in @targetCurr@) for a parent security and its
-- spun-off child securities, searching up to 7 days from @spinDate@ for the first day
-- on which quotations exist for all involved securities (TCGA 1992 s.130(1)(a)).
resolveSpinOffPrices ::
  PriceOracle ->
  Day ->
  CommoditySymbol ->
  CommoditySymbol ->
  [CommoditySymbol] ->
  (Quantity, Map CommoditySymbol Quantity)
resolveSpinOffPrices oracle spinDate targetCurr parentComm childComms =
  let lookupPos d sym
        | sym == targetCurr = Just 1
        | otherwise =
            case oracle (d, sym, Just targetCurr) of
              Just (_, r) | r > 0 -> Just r
              _ -> Nothing
      candidateDays = [addDays off spinDate | off <- [0 :: Integer .. 7]]
      tryDay d = do
        pPrice <- lookupPos d parentComm
        cPrices <- traverse (lookupPos d) childComms
        Just (pPrice, Map.fromList (zip childComms cPrices))
   in case [res | d <- candidateDays, Just res <- [tryDay d]] of
        res : _ -> res
        [] ->
          ( fromMaybe 0 (lookupPos spinDate parentComm),
            Map.fromList [(c, fromMaybe 0 (lookupPos spinDate c)) | c <- childComms]
          )

-- | Convert a posting 'Amount' to @targetCurr@ on @txnDate@ using the price oracle
-- or explicit @\@@ / @\@\@@ cost annotations, returning @Left missingSymbol@ when a
-- non-zero foreign amount has no price conversion available.
amountToTargetCurrencyChecked ::
  PriceOracle ->
  Day ->
  CommoditySymbol ->
  Amount ->
  Either CommoditySymbol Quantity
amountToTargetCurrencyChecked oracle txnDate targetCurr = go
  where
    go amt
      | aquantity amt == 0 = Right 0
      | otherwise =
          case oracle (txnDate, acommodity amt, Just targetCurr) of
            Just (_, rate) -> Right (aquantity amt * rate)
            Nothing
              | amountHasCommodity targetCurr amt -> Right (aquantity amt)
              | otherwise ->
                  case acost amt of
                    Just (TotalCost costAmt) -> (\v -> abs v * signum (aquantity amt)) <$> go costAmt
                    Just (UnitCost costAmt) -> (* aquantity amt) . abs <$> go costAmt
                    Nothing -> Left (acommodity amt)

lookupMarketValue :: PriceOracle -> Day -> CommoditySymbol -> CommoditySymbol -> Maybe Quantity
lookupMarketValue oracle d comm target =
  snd <$> oracle (d, comm, Just target)

-- | Pre-computed per-transaction context shared across commodity legs.
data TxnContext = TxnContext
  { oracle :: PriceOracle,
    isGainAcct :: Text -> Bool,
    targetCurrency :: CommoditySymbol,
    txn :: Transaction,
    toTarget :: Amount -> Quantity,
    toTargetChecked :: Amount -> Either CommoditySymbol Quantity,
    matchedAssetPostings :: [Posting],
    activeComms :: [CommoditySymbol],
    feePostings :: [Posting],
    stampDutyPostings :: [Posting],
    totalFees :: Quantity,
    totalStampDuty :: Quantity,
    chargeWarnings :: [JournalWarning],
    isIncomeOrEquity :: Bool,
    isSplit :: Bool,
    spinOffPricesByParent :: Map CommoditySymbol (Quantity, Map CommoditySymbol Quantity)
  }

buildTxnContext :: (Text -> Bool) -> PriceOracle -> Options -> Transaction -> TxnContext
buildTxnContext isGainAcct oracle opts txn =
  let txnDate = tdate txn
      desc = tdescription txn
      toTargetChecked = amountToTargetCurrencyChecked oracle txnDate opts.targetCurrency
      toTarget = fromRight 0 . toTargetChecked
      requested = nubOrd [c | c <- opts.commodities, not (T.null c)]
      isTarget sym
        | not (null requested) = sym `elem` requested
        | otherwise = not (isCurrencyCommodity opts.targetCurrency sym)
      matchedAssetPostings = filter (matchesPosting opts.accountQuery) (tpostings txn)
      activeComms =
        nubOrd
          [ sym
          | p <- matchedAssetPostings,
            amt <- postingAmounts p,
            let sym = acommodity amt,
            isTarget sym
          ]
      feePostings = filter (matchesAccount (Acct opts.feesAcctRegex) . paccount) (tpostings txn)
      feeAmts = concatMap postingAmounts feePostings
      totalFees = abs $ sum $ map toTarget feeAmts
      stampDutyPostings = filter (matchesAccount (Acct opts.stampDutyAcctRegex) . paccount) (tpostings txn)
      stampAmts = concatMap postingAmounts stampDutyPostings
      totalStampDuty = abs $ sum $ map toTarget stampAmts
      chargeWarnings
        | null activeComms = []
        | otherwise =
            [ MissingPriceWarning txnDate sym opts.targetCurrency desc
            | amt <- feeAmts ++ stampAmts,
              Left sym <- [toTargetChecked amt]
            ]
      isIncomeOrEquity =
        any (matchesAccount (Acct defaultIncomeOrEquityRegex) . paccount) (tpostings txn)
      isSplit =
        any (matchesAccount (Acct defaultSplitsRegex) . paccount) (tpostings txn)
      spinOffPairs = txnSpinOffEdges opts isTarget txn
      spinOffParents = nubOrd (map snd spinOffPairs)
      spinOffPricesByParent =
        Map.fromList
          [ ( parent,
              resolveSpinOffPrices
                oracle
                txnDate
                opts.targetCurrency
                parent
                [c | (c, p) <- spinOffPairs, p == parent]
            )
          | parent <- spinOffParents
          ]
   in TxnContext
        { oracle = oracle,
          isGainAcct = isGainAcct,
          targetCurrency = opts.targetCurrency,
          txn = txn,
          toTarget = toTarget,
          toTargetChecked = toTargetChecked,
          matchedAssetPostings = matchedAssetPostings,
          activeComms = activeComms,
          feePostings = feePostings,
          stampDutyPostings = stampDutyPostings,
          totalFees = totalFees,
          totalStampDuty = totalStampDuty,
          chargeWarnings = chargeWarnings,
          isIncomeOrEquity = isIncomeOrEquity,
          isSplit = isSplit,
          spinOffPricesByParent = spinOffPricesByParent
        }

classifyCommodityLeg ::
  TxnContext ->
  Map CommoditySymbol Quantity ->
  CommoditySymbol ->
  (Map CommoditySymbol Quantity, Maybe PendingLeg, [JournalWarning])
classifyCommodityLeg ctx bals comm =
  let txnDate = tdate ctx.txn
      desc = tdescription ctx.txn
      commPostings =
        filter (any (amountHasCommodity comm) . postingAmounts) ctx.matchedAssetPostings
      commAmounts =
        [ amt
        | p <- commPostings,
          amt <- postingAmounts p,
          amountHasCommodity comm amt
        ]
      netChange = sum (map aquantity commAmounts)
      currentBal = Map.findWithDefault 0 comm bals
      newBal = currentBal + netChange
      mSpinParent = detectSpinOffParent ctx.isSplit ctx.txn commPostings comm
      -- On acquisitions (netChange > 0), fall back to hledger 2 {...} lot cost basis
      -- when no @/@@ transacted cost is present; on disposals, {...} is a historical
      -- lot selector rather than the selling price so only @/@@ is used.
      effectiveCost amt
        | netChange > 0 = acost amt <|> (UnitCost <$> amountLotUnitBasis amt)
        | otherwise = acost amt
      costAmountOf amt = case effectiveCost amt of
        Just (TotalCost costAmt) -> Just costAmt
        Just (UnitCost costAmt) -> Just costAmt
        Nothing -> Nothing
      signedAmountCost amt = do
        cost <- effectiveCost amt
        pure $ case cost of
          TotalCost costAmt -> abs (ctx.toTarget costAmt) * signum (aquantity amt)
          UnitCost costAmt -> abs (ctx.toTarget costAmt) * aquantity amt
      valueFromCost
        | null commAmounts = Nothing
        | otherwise = abs . sum <$> traverse signedAmountCost commAmounts
      costWarnings =
        [ MissingPriceWarning txnDate sym ctx.targetCurrency desc
        | amt <- commAmounts,
          Just costAmt <- [costAmountOf amt],
          Left sym <- [ctx.toTargetChecked costAmt]
        ]
      isGainPosting p = ctx.isGainAcct (paccount p) || hasGainTypeTag p
      balancingPostings =
        [ p
        | p <- tpostings ctx.txn,
          p `notElem` commPostings,
          p `notElem` ctx.feePostings,
          p `notElem` ctx.stampDutyPostings,
          not (netChange < 0 && isGainPosting p)
        ]
      balancingAmts = concatMap postingAmounts balancingPostings
      valueFromBalancingPostings =
        abs $ sum $ map ctx.toTarget balancingAmts
      balancingWarnings =
        [ MissingPriceWarning txnDate sym ctx.targetCurrency desc
        | amt <- balancingAmts,
          isCurrencyCommodity ctx.targetCurrency (acommodity amt),
          Left sym <- [ctx.toTargetChecked amt]
        ]
      totalValue = fromMaybe valueFromBalancingPostings valueFromCost
      (mLeg, legWarns) =
        case mSpinParent of
          Just parentComm ->
            let (pPrice, cMap) =
                  Map.findWithDefault (0, Map.empty) parentComm ctx.spinOffPricesByParent
                cPrice = Map.findWithDefault 0 comm cMap
             in (Just (PendingSpinOff comm parentComm netChange cPrice pPrice newBal), [])
          Nothing
            | ctx.isSplit -> (Just (PendingRestruct comm currentBal newBal), [])
            | netChange > 0 && isNothing valueFromCost && totalValue < 0.01 && ctx.isIncomeOrEquity ->
                case lookupMarketValue ctx.oracle txnDate comm ctx.targetCurrency of
                  Just mktPrice ->
                    (Just (PendingGrant comm netChange mktPrice (mktPrice * netChange) newBal), [])
                  Nothing ->
                    ( Just (PendingGrant comm netChange 0 0 newBal),
                      [MissingPriceWarning txnDate comm ctx.targetCurrency desc]
                    )
            | netChange > 0 ->
                let tradeWarns = if isJust valueFromCost then costWarnings else balancingWarnings
                 in (Just (PendingBuy comm netChange valueFromCost totalValue newBal), tradeWarns)
            | netChange < 0 ->
                let tradeWarns = if isJust valueFromCost then costWarnings else balancingWarnings
                 in (Just (PendingSell comm (abs netChange) valueFromCost totalValue newBal), tradeWarns)
            | otherwise -> (Nothing, [])
   in case mLeg of
        Nothing -> (bals, Nothing, legWarns)
        Just leg -> (Map.insert comm newBal bals, Just leg, legWarns)

attachTxnCharges :: Quantity -> Quantity -> [PendingLeg] -> [(PendingLeg, Quantity, Quantity)]
attachTxnCharges totalFees totalStampDuty pendingLegs =
  let indexed = zip [0 :: Int ..] pendingLegs
      tradeLegs = [(idx, l, w) | (idx, l) <- indexed, Just w <- [legWeight l]]
      feeMap =
        Map.fromList $
          zip
            [idx | (idx, _, _) <- tradeLegs]
            (apportionAmount totalFees [w | (_, _, w) <- tradeLegs])
      buyLegs = [(idx, w) | (idx, l, w) <- tradeLegs, isBuyLeg l]
      taxTargets
        | not (null buyLegs) = buyLegs
        | otherwise = [(idx, w) | (idx, _, w) <- tradeLegs]
      taxMap =
        Map.fromList $
          zip
            [idx | (idx, _) <- taxTargets]
            (apportionAmount totalStampDuty [w | (_, w) <- taxTargets])
   in [ (leg, Map.findWithDefault 0 idx feeMap, Map.findWithDefault 0 idx taxMap)
      | (idx, leg) <- indexed
      ]

finalizePendingLeg :: Transaction -> (PendingLeg, Quantity, Quantity) -> CgtRow
finalizePendingLeg txn (leg, legFees, legTax) =
  let txnDate = tdate txn
      desc = tdescription txn
      grantNote
        | T.null desc = "Grant/Vest (market value)"
        | otherwise = desc
   in case leg of
        PendingRestruct comm oldBal newBal ->
          Restructuring
            RestructuringRow
              { date = txnDate,
                commodity = comm,
                oldQty = oldBal,
                newQty = newBal
              }
        PendingSpinOff comm parentComm qty childPrice parentPrice newBal ->
          SpinOff
            SpinOffRow
              { date = txnDate,
                commodity = comm,
                parentCommodity = parentComm,
                qty = qty,
                balance = newBal,
                childPrice = childPrice,
                parentPrice = parentPrice,
                expenses = legFees + legTax,
                notes = desc
              }
        PendingGrant comm qty mktPrice grossAmount newBal ->
          Trade
            TradeRow
              { date = txnDate,
                tradeType = Buy,
                commodity = comm,
                qty = qty,
                price = mktPrice,
                grossAmount = grossAmount,
                expenses = legFees,
                tax = legTax,
                balance = newBal,
                notes = grantNote
              }
        PendingBuy comm qty mCost totalVal newBal ->
          let grossAmount = case mCost of
                Just _ -> totalVal -- Value from @/@@ is pre-fees
                Nothing -> totalVal - legFees - legTax
              price = if qty /= 0 then grossAmount / qty else 0
           in Trade
                TradeRow
                  { date = txnDate,
                    tradeType = Buy,
                    commodity = comm,
                    qty = qty,
                    price = price,
                    grossAmount = grossAmount,
                    expenses = legFees,
                    tax = legTax,
                    balance = newBal,
                    notes = desc
                  }
        PendingSell comm qty mCost totalVal newBal ->
          let grossAmount = case mCost of
                Just _ -> totalVal -- Value from @/@@ is gross proceeds
                Nothing -> totalVal + legFees + legTax
              price = if qty /= 0 then grossAmount / qty else 0
           in Trade
                TradeRow
                  { date = txnDate,
                    tradeType = Sell,
                    commodity = comm,
                    qty = qty,
                    price = price,
                    grossAmount = grossAmount,
                    expenses = legFees,
                    tax = legTax,
                    balance = newBal,
                    notes = desc
                  }

processTxnStepWithGainCheck ::
  (Text -> Bool) ->
  PriceOracle ->
  Options ->
  Map CommoditySymbol Quantity ->
  Transaction ->
  (Map CommoditySymbol Quantity, [CgtRow], [JournalWarning])
processTxnStepWithGainCheck isGainAcct oracle opts balMap txn =
  let ctx = buildTxnContext isGainAcct oracle opts txn
      step (bs, revLegs, revWarns) comm =
        let (bs', mLeg, legWarns) = classifyCommodityLeg ctx bs comm
         in (bs', maybe revLegs (: revLegs) mLeg, reverse legWarns ++ revWarns)
      (finalBals, revPendingLegs, revLegWarns) = F.foldl' step (balMap, [], []) ctx.activeComms
      pendingLegs = reverse revPendingLegs
      chargedLegs = attachTxnCharges ctx.totalFees ctx.totalStampDuty pendingLegs
   in ( finalBals,
        map (finalizePendingLeg txn) chargedLegs,
        ctx.chargeWarnings ++ reverse revLegWarns
      )

-- | Process a single @hledger@ 'Transaction', returning updated running share balances,
-- newly emitted 'CgtRow's, and any 'JournalWarning's for this transaction.
processTxnStepWithWarnings ::
  PriceOracle ->
  Options ->
  Map CommoditySymbol Quantity ->
  Transaction ->
  (Map CommoditySymbol Quantity, [CgtRow], [JournalWarning])
processTxnStepWithWarnings = processTxnStepWithGainCheck (const False)

-- | Process a single @hledger@ 'Transaction', returning updated running share balances
-- and any newly emitted 'CgtRow's for this transaction.
processTxnStep ::
  PriceOracle ->
  Options ->
  Map CommoditySymbol Quantity ->
  Transaction ->
  (Map CommoditySymbol Quantity, [CgtRow])
processTxnStep oracle opts balMap txn =
  let (bals, rows, _) = processTxnStepWithWarnings oracle opts balMap txn
   in (bals, rows)

-- | Fold-friendly wrapper around 'processTxnStep' appending newly extracted rows.
processTxn ::
  PriceOracle ->
  Options ->
  (Map CommoditySymbol Quantity, [CgtRow]) ->
  Transaction ->
  (Map CommoditySymbol Quantity, [CgtRow])
processTxn oracle opts (bals, rows) txn =
  let (bals', newRows) = processTxnStep oracle opts bals txn
   in (bals', rows ++ newRows)
