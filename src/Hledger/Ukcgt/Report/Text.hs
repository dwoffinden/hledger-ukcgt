-- | Plain-text UK Capital Gains Tax report rendering (@-o text@).
module Hledger.Ukcgt.Report.Text
  ( renderPortfolioTextReportWithIncomeAndWarnings,
    renderPortfolioTextReportWithIncome,
    renderPortfolioTextReportWithDetails,
    renderPortfolioTextReportWithPrices,
    renderPortfolioTextReport,
    renderTextReport,
  )
where

import Data.Char (isAlpha)
import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import Data.List (groupBy, sortOn, transpose)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, maybeToList)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import qualified Data.Text as T
import Hledger.Ukcgt.Calc (calculatePortfolioCgtWithEri)
import Hledger.Ukcgt.Calc.Types
  ( CommodityYearPool (..),
    CorporateAction (..),
    EriDetails (..),
    MarketValuation (..),
    MatchPiece (..),
    MatchRule (..),
    MatchedDisposal (..),
    PortfolioCgtReport (..),
    PortfolioTaxYearSummary (..),
    RestructuringDetails (..),
    S104Pool (..),
    SpinOffDetails (..),
    corporateActionDate,
    disposalAllowableCost,
    disposalGainLoss,
    formatCalcError,
    formatMoney,
    formatShareQty,
    portfolioGainsBeforeAutumnBudget2024,
    portfolioGainsFromAutumnBudget2024,
    portfolioLossesBeforeAutumnBudget2024,
    portfolioLossesFromAutumnBudget2024,
    roundToPence,
  )
import Hledger.Ukcgt.Currency (isSterling, targetCurrencyIsoCode)
import Hledger.Ukcgt.Eri (ResolvedEri)
import Hledger.Ukcgt.Income
  ( IncomeBucket (..),
    IncomeEntry,
    IncomeOrigin (..),
    TaxYearIncomeSummary (..),
    aggregateTaxYearIncome,
  )
import Hledger.Ukcgt.TaxYear
  ( TaxYear (..),
    formatTaxYear,
    sa108ProceedsThreshold,
    taxYearEnd,
    taxYearOf,
    taxYearStart,
  )
import Hledger.Ukcgt.Types (CgtRow, JournalWarning, formatHmrcCountry, formatJournalWarning)
import Text.Printf (printf)

formatUnitRate :: Text -> Rational -> Rational -> Text
formatUnitRate targetCurrency totalAmount qty
  | qty <= 0 = ""
  | otherwise = " [@ " <> formatMoney targetCurrency (totalAmount / qty) <> "/share]"

formatSignedMoney :: Text -> Rational -> Text
formatSignedMoney targetCurrency amount
  | roundToPence amount > 0 = "+" <> formatMoney targetCurrency amount
  | otherwise = formatMoney targetCurrency amount

formatPool :: Text -> Text -> S104Pool -> Text
formatPool commodity targetCurrency pool =
  formatShareQty pool.qty
    <> " "
    <> commodity
    <> " (cost "
    <> formatMoney targetCurrency pool.cost
    <> ")"
    <> formatUnitRate targetCurrency pool.cost pool.qty

formatCorporateAction :: Text -> CorporateAction -> Text
formatCorporateAction targetCurrency (RestructuringAction r) =
  let ratio = r.newQty / r.oldQty
      n = numerator ratio
      d = denominator ratio
      kindLabel
        | ratio > 1 = "split"
        | ratio < 1 = "consolidation"
        | otherwise = "restructuring"
   in "  - "
        <> T.pack (show r.date)
        <> ": "
        <> T.pack (show n)
        <> ":"
        <> T.pack (show d)
        <> " "
        <> kindLabel
        <> " (S104 pool: "
        <> formatShareQty r.oldPoolQty
        <> " -> "
        <> formatShareQty r.newPoolQty
        <> " "
        <> r.commodity
        <> ", cost "
        <> formatMoney targetCurrency r.poolCost
        <> " unchanged)"
formatCorporateAction targetCurrency (SpinOffAction s) =
  let childPct :: Double
      childPct
        | s.parentOldCost > 0 = fromRational ((s.apportionedCost / s.parentOldCost) * 100)
        | otherwise = 0
      parentPct :: Double
      parentPct
        | s.parentOldCost > 0 = fromRational ((s.parentNewCost / s.parentOldCost) * 100)
        | otherwise = 100
      pctText = T.pack (printf "%.2f%% / %.2f%%" parentPct childPct)
   in "  - "
        <> T.pack (show s.date)
        <> ": Spin-off "
        <> formatShareQty s.qty
        <> " "
        <> s.commodity
        <> " from "
        <> formatShareQty s.parentQty
        <> " "
        <> s.parentCommodity
        <> " (cost "
        <> formatMoney targetCurrency s.parentOldCost
        <> " -> "
        <> formatMoney targetCurrency s.parentNewCost
        <> " "
        <> s.parentCommodity
        <> " + "
        <> formatMoney targetCurrency s.apportionedCost
        <> " "
        <> s.commodity
        <> ", "
        <> pctText
        <> ")"

formatMatchRule :: MatchRule -> Text
formatMatchRule SameDay = "Same-day (s.105)"
formatMatchRule (BedAndBreakfast acqDate) = "30-day B&B (" <> T.pack (show acqDate) <> ")"
formatMatchRule Section104 = "Section 104 pool"

formatCurrencyRate :: Text -> Rational -> Text
formatCurrencyRate curr rate =
  let prefix
        | not (T.null curr) && T.all isAlpha curr = curr <> " "
        | otherwise = curr
   in prefix <> formatShareQty rate

formatEriEvent :: Text -> Text -> EriDetails -> Text
formatEriEvent indent targetCurrency e =
  let rateText
        | e.originalCurrency == targetCurrencyIsoCode targetCurrency =
            formatCurrencyRate targetCurrency e.eriPerUnitTarget
        | otherwise =
            formatCurrencyRate e.originalCurrency e.eriPerUnitOriginal
              <> " -> "
              <> formatCurrencyRate targetCurrency e.eriPerUnitTarget
   in indent
        <> "- "
        <> T.pack (show e.distributionDate)
        <> " (period end "
        <> T.pack (show e.reportingPeriodEnd)
        <> "): "
        <> e.commodity
        <> " ("
        <> e.isin
        <> ") "
        <> formatShareQty e.unitsHeld
        <> " units @ "
        <> rateText
        <> "/unit -> +"
        <> formatMoney targetCurrency e.totalEri
        <> " S104 cost ("
        <> formatMoney targetCurrency e.poolCostBefore
        <> " -> "
        <> formatMoney targetCurrency e.poolCostAfter
        <> ")"

renderAlignedTableWithIndent :: Text -> [Bool] -> [Text] -> [[Text]] -> Maybe [Text] -> [Text]
renderAlignedTableWithIndent indent aligns headers rows mFooterRow =
  let allRows = headers : rows ++ maybeToList mFooterRow
      colWidths = map (foldl' max 0 . map T.length) (transpose allRows)
      padCell isRight w txt =
        let pad = T.replicate (max 0 (w - T.length txt)) " "
         in if isRight then pad <> txt else txt <> pad
      formatRow cells =
        T.stripEnd $ indent <> T.intercalate "   " (zipWith3 padCell aligns colWidths cells)
      sepRow =
        indent <> T.intercalate "   " [T.replicate w "-" | w <- colWidths]
      footerLines = case mFooterRow of
        Nothing -> []
        Just fRow -> [sepRow, formatRow fRow]
   in [formatRow headers, sepRow] ++ map formatRow rows ++ footerLines

renderAlignedTable :: [Bool] -> [Text] -> [[Text]] -> Maybe [Text] -> [Text]
renderAlignedTable = renderAlignedTableWithIndent "  "

renderPortfolioOverviewTable :: Text -> [PortfolioTaxYearSummary] -> [Text]
renderPortfolioOverviewTable targetCurrency summaries =
  let aligns = [False, True, True, True, True, True, True, True]
      headers =
        [ "Tax Year",
          "Disposals",
          "Proceeds",
          "Costs",
          "Gains",
          "Losses",
          "Net Gain/Loss",
          "Taxable*"
        ]
      mkRow ptys =
        let taxableCell
              | not (isSterling targetCurrency) = "n/a"
              | otherwise =
                  maybe "unknown" (formatMoney targetCurrency) ptys.taxableGain
         in [ formatTaxYear ptys.taxYear,
              T.pack (show ptys.disposalCount),
              formatMoney targetCurrency ptys.grossProceeds,
              formatMoney targetCurrency ptys.allowableCosts,
              formatMoney targetCurrency ptys.totalGains,
              formatMoney targetCurrency ptys.totalLosses,
              formatMoney targetCurrency ptys.netGain,
              taxableCell
            ]
   in ("Overview Across Tax Years:" : renderAlignedTable aligns headers (map mkRow summaries) Nothing)
        ++ [""]

renderDisposal :: Text -> (Int, MatchedDisposal) -> [Text]
renderDisposal targetCurrency (idx, disp) =
  let dispCostsSuffix
        | roundToPence disp.disposalCosts == 0 = ""
        | otherwise = " (disposal costs: " <> formatMoney targetCurrency disp.disposalCosts <> ")"
      headerLine =
        "  "
          <> T.pack (show idx)
          <> ". "
          <> T.pack (show disp.date)
          <> ": Sold "
          <> formatShareQty disp.qty
          <> " "
          <> disp.commodity
          <> " for "
          <> formatMoney targetCurrency disp.grossProceeds
          <> dispCostsSuffix
          <> formatUnitRate targetCurrency disp.grossProceeds disp.qty
      matchLines =
        [ "       - "
            <> formatMatchRule piece.rule
            <> ": "
            <> formatShareQty piece.qty
            <> " "
            <> disp.commodity
            <> " (cost "
            <> formatMoney targetCurrency piece.acquisitionCost
            <> ")"
            <> formatUnitRate targetCurrency piece.acquisitionCost piece.qty
        | piece <- disp.matches
        ]
      gl = disposalGainLoss disp
      glText
        | roundToPence gl < 0 = "Loss: " <> formatMoney targetCurrency (negate gl)
        | otherwise = "Gain: " <> formatMoney targetCurrency gl
      costGainLine =
        "     Allowable cost: "
          <> formatMoney targetCurrency (disposalAllowableCost disp)
          <> " | "
          <> glText
      poolAfterLine =
        "     S104 pool after: " <> formatPool disp.commodity targetCurrency disp.poolAfter
   in [headerLine, "     Matched:"] ++ matchLines ++ [costGainLine, poolAfterLine]

hasPortfolioPennyRoundingDrift :: PortfolioTaxYearSummary -> Bool
hasPortfolioPennyRoundingDrift ptys =
  let gls = map disposalGainLoss ptys.disposals
      rProceeds = sum [roundToPence d.grossProceeds | d <- ptys.disposals]
      rCosts = sum [roundToPence (disposalAllowableCost d) | d <- ptys.disposals]
      rGains = sum [roundToPence g | g <- gls, roundToPence g > 0]
      rLosses = sum [roundToPence (negate g) | g <- gls, roundToPence g < 0]
   in rProceeds /= roundToPence ptys.grossProceeds
        || rCosts /= roundToPence ptys.allowableCosts
        || rGains /= roundToPence ptys.totalGains
        || rLosses /= roundToPence ptys.totalLosses

formatCrossYearBnbNote :: Text -> TaxYear -> CommodityYearPool -> [Text]
formatCrossYearBnbNote indent ty cyp
  | cyp.physicalClosingQty /= cyp.closingPool.qty =
      let diff = abs (cyp.closingPool.qty - cyp.physicalClosingQty)
          endDayText = T.pack (show (taxYearEnd ty))
       in [ indent
              <> "(held on "
              <> endDayText
              <> ": "
              <> formatShareQty cyp.physicalClosingQty
              <> " "
              <> cyp.commodity
              <> "; "
              <> formatShareQty diff
              <> " "
              <> cyp.commodity
              <> " matched via B&B after 5 April)"
          ]
  | otherwise = []

renderAllowanceInfo :: Text -> PortfolioTaxYearSummary -> (Text, Text, [Text])
renderAllowanceInfo targetCurrency ptys
  | not (isSterling targetCurrency) =
      ( "n/a (target currency is not GBP/£)",
        "n/a (target currency is not GBP/£)",
        []
      )
  | otherwise =
      case (ptys.annualExemptAmount, ptys.taxableGain) of
        (Just aea, Just taxable) ->
          ( formatMoney targetCurrency aea,
            formatMoney targetCurrency taxable,
            ["  (* assuming no other chargeable disposals or losses)"]
          )
        _ ->
          ( "unknown (outside 2008/09-2026/27)",
            "unknown",
            []
          )

renderClosingPools :: Text -> TaxYear -> [CommodityYearPool] -> [Text]
renderClosingPools targetCurrency ty [cyp] =
  ("  Closing S104 pool:    " <> formatPool cyp.commodity targetCurrency cyp.closingPool)
    : formatCrossYearBnbNote "                        " ty cyp
renderClosingPools targetCurrency ty manyPools =
  let relevantPools =
        [ cyp
        | cyp <- manyPools,
          cyp.closingPool.qty > 0
            || cyp.physicalClosingQty /= 0
            || cyp.activeInYear
        ]
      shown = if null relevantPools then manyPools else relevantPools
      renderOnePool cyp =
        ("    - " <> formatPool cyp.commodity targetCurrency cyp.closingPool)
          : formatCrossYearBnbNote "      " ty cyp
   in "  Closing S104 pools:" : concatMap renderOnePool shown

renderPortfolioTaxYear :: Text -> [CorporateAction] -> [EriDetails] -> PortfolioTaxYearSummary -> [Text]
renderPortfolioTaxYear targetCurrency allActions allEris ptys =
  let sterling = isSterling targetCurrency
      yearHeader =
        "=== Tax Year "
          <> formatTaxYear ptys.taxYear
          <> " ("
          <> T.pack (show (taxYearStart ptys.taxYear))
          <> " to "
          <> T.pack (show (taxYearEnd ptys.taxYear))
          <> ") ==="
      (aeaText, taxableText, footnoteLines) = renderAllowanceInfo targetCurrency ptys
      hasKnownAea = sterling && isJust ptys.annualExemptAmount
      disposalsVal = T.pack (show ptys.disposalCount)
      proceedsVal = formatMoney targetCurrency ptys.grossProceeds
      costsVal = formatMoney targetCurrency ptys.allowableCosts
      gainsVal = formatMoney targetCurrency ptys.totalGains
      lossesVal = formatMoney targetCurrency ptys.totalLosses
      netVal = formatMoney targetCurrency ptys.netGain
      preGainVal = formatMoney targetCurrency (portfolioGainsBeforeAutumnBudget2024 ptys)
      postGainVal = formatMoney targetCurrency (portfolioGainsFromAutumnBudget2024 ptys)
      preLossVal = formatMoney targetCurrency (portfolioLossesBeforeAutumnBudget2024 ptys)
      postLossVal = formatMoney targetCurrency (portfolioLossesFromAutumnBudget2024 ptys)
      valWidth =
        foldl'
          max
          9
          ( map
              T.length
              ( [disposalsVal, proceedsVal, costsVal, gainsVal, lossesVal, netVal]
                  ++ (if hasKnownAea then [aeaText, taxableText] else [])
                  ++ (if ptys.taxYear == TaxYear 2024 && ptys.totalGains > 0 then [preGainVal, postGainVal] else [])
                  ++ (if ptys.taxYear == TaxYear 2024 && ptys.totalLosses > 0 then [preLossVal, postLossVal] else [])
              )
          )
      padVal v = T.replicate (max 0 (valWidth - T.length v)) " " <> v
      fmtField label val mTag =
        let labelPad = label <> T.replicate (max 1 (22 - T.length label)) " "
            tagSuffix = case mTag of
              Just tag | sterling && not (T.null tag) -> "   " <> tag
              _ -> ""
         in "  " <> labelPad <> padVal val <> tagSuffix
      fmtProseField label prose =
        let labelPad = label <> T.replicate (max 1 (22 - T.length label)) " "
         in "  " <> labelPad <> prose
      postBudgetNote
        | sterling = "(post-Budget rate period) [Box 51]"
        | otherwise = "(post-Budget rate period)"
      fmtSubField label val note =
        let labelPad = label <> T.replicate (max 1 (20 - T.length label)) " "
         in "    " <> labelPad <> padVal val <> "   " <> note
      budgetSplitLines
        | ptys.taxYear == TaxYear 2024 && ptys.totalGains > 0 =
            [ fmtSubField "to 29 Oct 2024:" preGainVal "(pre-Budget rate period)",
              fmtSubField "from 30 Oct 2024:" postGainVal postBudgetNote
            ]
        | otherwise = []
      budgetLossSplitLines
        | ptys.taxYear == TaxYear 2024 && ptys.totalLosses > 0 =
            [ fmtSubField "to 29 Oct 2024:" preLossVal "(pre-Budget rate period)",
              fmtSubField "from 30 Oct 2024:" postLossVal postBudgetNote
            ]
        | otherwise = []
      sa108Heading
        | sterling = "SA108 Summary:"
        | otherwise = "Capital Gains Summary:"
      sa108NoteLines
        | sterling =
            ["  (Boxes 23-27: listed shares & securities; whole £: round proceeds/gains down, costs/losses up)"]
        | otherwise = []
      proceedsThresholdLines =
        case (sterling, ptys.taxableGain, sa108ProceedsThreshold ptys.taxYear) of
          (True, Just 0, Just thresh)
            | ptys.grossProceeds > thresh ->
                let threshDesc
                      | ptys.taxYear >= TaxYear 2023 = formatMoney targetCurrency thresh
                      | otherwise = formatMoney targetCurrency thresh <> " (4x AEA)"
                 in [ "  (Note: SA108 still required if in Self Assessment — disposal proceeds exceed "
                        <> threshDesc
                        <> ")"
                    ]
          _ -> []
      closingPoolsLines = renderClosingPools targetCurrency ptys.taxYear ptys.closingPools
      lossNoteLines
        | roundToPence ptys.netGain < 0 =
            [ "  (Net loss of "
                <> formatMoney targetCurrency (negate ptys.netGain)
                <> " available to claim/carry forward; prior-year losses are not deducted above)"
            ]
        | otherwise = []
      roundingNoteLines
        | hasPortfolioPennyRoundingDrift ptys =
            ["  (Note: year totals sum exact unrounded figures before rounding to pence)"]
        | otherwise = []
      aeaLine
        | hasKnownAea = fmtField "Annual Exempt Amount:" aeaText Nothing
        | otherwise = fmtProseField "Annual Exempt Amount:" aeaText
      taxableLine
        | hasKnownAea = fmtField "Taxable gain*:" taxableText Nothing
        | otherwise = fmtProseField "Taxable gain*:" taxableText
      summaryLines =
        [ yearHeader,
          sa108Heading,
          fmtField "Disposals:" disposalsVal (Just "[Box 23]"),
          fmtField "Disposal proceeds:" proceedsVal (Just "[Box 24]"),
          fmtField "Allowable costs:" costsVal (Just "[Box 25]"),
          fmtField "Gains before losses:" gainsVal (Just "[Box 26]")
        ]
          ++ budgetSplitLines
          ++ [fmtField "Losses in the year:" lossesVal (Just "[Box 27]")]
          ++ budgetLossSplitLines
          ++ sa108NoteLines
          ++ proceedsThresholdLines
          ++ roundingNoteLines
          ++ [ "",
               "Tax Summary & Closing Pools:",
               fmtField "Net gain/loss:" netVal Nothing,
               aeaLine,
               taxableLine
             ]
          ++ closingPoolsLines
          ++ footnoteLines
          ++ lossNoteLines
      yearActions = [ca | ca <- allActions, taxYearOf (corporateActionDate ca) == ptys.taxYear]
      corporateActionSection
        | null yearActions = []
        | otherwise =
            ["", "Corporate actions:"]
              ++ map (formatCorporateAction targetCurrency) yearActions
      yearEris = [e | e <- allEris, taxYearOf e.distributionDate == ptys.taxYear]
      eriSection
        | null yearEris = []
        | otherwise =
            [ "",
              "Excess Reported Income (taxable as income in " <> formatTaxYear ptys.taxYear <> "):"
            ]
              ++ map (formatEriEvent "  " targetCurrency) yearEris
              ++ [ "  Total ERI for "
                     <> formatTaxYear ptys.taxYear
                     <> ": "
                     <> formatMoney targetCurrency (sum [e.totalEri | e <- yearEris])
                 ]
      disposalBlocks =
        concatMap (renderDisposal targetCurrency) (zip [1 :: Int ..] ptys.disposals)
   in summaryLines
        ++ corporateActionSection
        ++ eriSection
        ++ ["", "Disposals:"]
        ++ disposalBlocks
        ++ [""]

wrapCommodityHeader :: [Text] -> [Text]
wrapCommodityHeader [] = []
wrapCommodityHeader comms =
  let n = length comms
      prefix = "Commodities (" <> T.pack (show n) <> "): "
      tokens =
        [ c <> (if idx < n then "," else "")
        | (idx, c) <- zip [1 :: Int ..] comms
        ]
      stepLines [] cur = [cur]
      stepLines (tok : rest) cur
        | T.length cur + 1 + T.length tok <= 80 = stepLines rest (cur <> " " <> tok)
        | otherwise = cur : stepLines rest ("  " <> tok)
   in case tokens of
        [] -> []
        t0 : rest -> stepLines rest (prefix <> t0)

renderFinalPoolsSection :: Text -> Map Text MarketValuation -> [(Text, S104Pool)] -> [Text]
renderFinalPoolsSection targetCurrency valuations finalPools =
  case finalPools of
    [(comm, pool)] ->
      let baseLine = "Final Section 104 pool: " <> formatPool comm targetCurrency pool
          mktLines = case Map.lookup comm valuations of
            Just val
              | pool.qty > 0 ->
                  let mktValue = pool.qty * val.unitPrice
                      unrealised = mktValue - pool.cost
                   in [ "  Market value: "
                          <> formatMoney targetCurrency mktValue
                          <> " [@ "
                          <> formatMoney targetCurrency val.unitPrice
                          <> "/share on "
                          <> T.pack (show val.priceDate)
                          <> "] | Unrealised gain/loss: "
                          <> formatSignedMoney targetCurrency unrealised
                      ]
            _ -> []
       in baseLine : mktLines
    manyPools ->
      let nonZeroPools = [(c, p) | (c, p) <- manyPools, p.qty > 0]
          hasAnyValuation = any (\(c, _) -> Map.member c valuations) nonZeroPools
       in if null nonZeroPools
            then ["Final Section 104 pools: none (all holdings disposed)"]
            else
              if not hasAnyValuation
                then
                  "Final Section 104 pools:"
                    : [ "  - " <> formatPool comm targetCurrency pool
                      | (comm, pool) <- nonZeroPools
                      ]
                else renderValuedPoolsTable targetCurrency valuations nonZeroPools

renderValuedPoolsTable :: Text -> Map Text MarketValuation -> [(Text, S104Pool)] -> [Text]
renderValuedPoolsTable targetCurrency valuations nonZeroPools =
  let aligns = [False, True, True, True, True, True, True]
      headers = ["Asset", "Units", "Cost", "Avg Cost", "Value", "Price (Date)", "Unrealised"]
      mkRow (comm, pool) =
        let avgCost = formatMoney targetCurrency (pool.cost / pool.qty)
         in case Map.lookup comm valuations of
              Nothing ->
                [ comm,
                  formatShareQty pool.qty,
                  formatMoney targetCurrency pool.cost,
                  avgCost,
                  "n/a",
                  "n/a",
                  "n/a"
                ]
              Just val ->
                let mktVal = pool.qty * val.unitPrice
                    unreal = mktVal - pool.cost
                    priceWithDate =
                      formatMoney targetCurrency val.unitPrice
                        <> " ("
                        <> T.pack (show val.priceDate)
                        <> ")"
                 in [ comm,
                      formatShareQty pool.qty,
                      formatMoney targetCurrency pool.cost,
                      avgCost,
                      formatMoney targetCurrency mktVal,
                      priceWithDate,
                      formatSignedMoney targetCurrency unreal
                    ]
      totalCost = sum [p.cost | (_, p) <- nonZeroPools]
      pricedFigures =
        [ (p.qty * val.unitPrice, p.qty * val.unitPrice - p.cost)
        | (c, p) <- nonZeroPools,
          Just val <- [Map.lookup c valuations]
        ]
      unpricedComms = [c | (c, _) <- nonZeroPools, not (Map.member c valuations)]
      star = if null unpricedComms then "" else "*"
      mTotalRow
        | length nonZeroPools > 1 =
            Just
              [ "Total",
                "",
                formatMoney targetCurrency totalCost,
                "",
                formatMoney targetCurrency (sum (map fst pricedFigures)) <> star,
                "",
                formatSignedMoney targetCurrency (sum (map snd pricedFigures)) <> star
              ]
        | otherwise = Nothing
      footnoteLines
        | length nonZeroPools > 1 && not (null unpricedComms) =
            ["  (* excludes unpriced holdings: " <> T.intercalate ", " unpricedComms <> ")"]
        | otherwise = []
   in "Final Section 104 pools:"
        : renderAlignedTable aligns headers (map mkRow nonZeroPools) mTotalRow
        ++ footnoteLines

renderOrphanErisSection :: Text -> [EriDetails] -> [Text]
renderOrphanErisSection _ [] = []
renderOrphanErisSection targetCurrency orphanEris =
  let grouped =
        groupBy ((==) `on` (taxYearOf . (.distributionDate))) $
          sortOn (\e -> (taxYearOf e.distributionDate, e.distributionDate, e.commodity)) orphanEris
      renderGroup [] = []
      renderGroup grp@(firstE : _) =
        let ty = taxYearOf firstE.distributionDate
         in ("  Tax Year " <> formatTaxYear ty <> ":")
              : map (formatEriEvent "    " targetCurrency) grp
              ++ [ "    Total ERI for "
                     <> formatTaxYear ty
                     <> ": "
                     <> formatMoney targetCurrency (sum [e.totalEri | e <- grp])
                 ]
   in ("Excess Reported Income (in tax years without disposals):" : concatMap renderGroup grouped)
        ++ [""]

renderIncomeSummarySection :: Text -> Bool -> [IncomeEntry] -> [EriDetails] -> [Text]
renderIncomeSummarySection _ False _ _ = []
renderIncomeSummarySection targetCurrency True entries eris =
  case aggregateTaxYearIncome entries eris of
    [] ->
      [ "Income Summary (Dividends, ERI & Interest):",
        "  No matched dividend, ERI, or interest income recorded.",
        ""
      ]
    summaries ->
      let sterling = isSterling targetCurrency
          hasUnclass = any (\s -> roundToPence s.totalUnclassifiedDividends /= 0) summaries
          hasWht = any (\s -> roundToPence s.totalWithholdingTax /= 0) summaries
          hasUkInt = any (\s -> roundToPence s.totalUkInterest /= 0) summaries
          hasForeignInt = any (\s -> roundToPence s.totalForeignInterest /= 0) summaries
          hasUnclassInt = any (\s -> roundToPence s.totalUnclassifiedInterest /= 0) summaries
          splitInterestCols = hasForeignInt || (hasUkInt && hasUnclassInt)
          interestHeaders
            | splitInterestCols =
                ["UK Interest" | hasUkInt || hasForeignInt]
                  ++ ["Foreign Interest" | hasForeignInt]
                  ++ ["Other Interest" | hasUnclassInt]
            | hasUkInt && not hasUnclassInt = ["UK Interest"]
            | otherwise = ["Interest"]
          interestCells s
            | splitInterestCols =
                [formatMoney targetCurrency s.totalUkInterest | hasUkInt || hasForeignInt]
                  ++ [formatMoney targetCurrency s.totalForeignInterest | hasForeignInt]
                  ++ [formatMoney targetCurrency s.totalUnclassifiedInterest | hasUnclassInt]
            | hasUkInt && not hasUnclassInt = [formatMoney targetCurrency s.totalUkInterest]
            | otherwise = [formatMoney targetCurrency s.totalInterest]
          headers =
            ["Tax Year", "UK Divs", "Foreign Divs", "ERI"]
              ++ ["Other Divs" | hasUnclass]
              ++ ["Total Divs"]
              ++ ["Foreign WHT" | hasWht]
              ++ interestHeaders
          aligns = False : replicate (length headers - 1) True
          mkRow s =
            [ formatTaxYear s.taxYear,
              formatMoney targetCurrency s.totalUkDividends,
              formatMoney targetCurrency s.totalForeignDividendsCash,
              formatMoney targetCurrency s.totalForeignDividendsEri
            ]
              ++ [formatMoney targetCurrency s.totalUnclassifiedDividends | hasUnclass]
              ++ [formatMoney targetCurrency s.totalDividends]
              ++ [formatMoney targetCurrency s.totalWithholdingTax | hasWht]
              ++ interestCells s
          tableLines =
            "Income Summary (Dividends, ERI & Interest):"
              : renderAlignedTable aligns headers (map mkRow summaries) Nothing
          hasAnyUkDiv = any (\s -> roundToPence s.totalUkDividends /= 0) summaries
          hasAnyDomesticInt =
            any (\s -> roundToPence (s.totalUkInterest + s.totalUnclassifiedInterest) /= 0) summaries
          tr3DomesticNote
            | sterling && (hasAnyUkDiv || hasAnyDomesticInt) =
                ["  (SA100 TR3: UK Divs -> Box 4 shares / Box 5 AUTs & OEICs; untaxed UK interest -> Box 2)"]
            | otherwise = []
          eligibleBox6 s =
            let forDivGross = s.totalForeignDividendsCash + s.totalForeignDividendsEri
                divWht = sum [roundToPence b.withholdingTax | b <- s.dividendBuckets]
             in roundToPence forDivGross > 0 && forDivGross <= 500 && divWht == 0
          tr3Box6Note
            | sterling && any eligibleBox6 summaries =
                ["  (Note: foreign dividends <= £500 with no WHT can go in SA100 TR3 Box 6 if SA106 is not otherwise needed)"]
            | otherwise = []
          foreignDivRows =
            [ (s.taxYear, code, b)
            | s <- summaries,
              b <- s.dividendBuckets,
              ForeignOrigin code <- [b.origin]
            ]
          foreignDivSection
            | null foreignDivRows = []
            | otherwise =
                [ "",
                  "  Foreign Dividends & ERI by Country (SA106 Page F2):"
                ]
                  ++ renderAlignedTableWithIndent
                    "    "
                    [False, False, True, True, True, True]
                    ["Tax Year", "Country (Col A)", "Cash Divs", "ERI", "Gross (Col B)", "Foreign Tax (Col C)"]
                    [ [ formatTaxYear ty,
                        formatHmrcCountry code,
                        formatMoney targetCurrency b.cashAmount,
                        formatMoney targetCurrency b.eriAmount,
                        formatMoney targetCurrency (b.cashAmount + b.eriAmount),
                        formatMoney targetCurrency b.withholdingTax
                      ]
                    | (ty, code, b) <- foreignDivRows
                    ]
                    Nothing
          foreignIntRows =
            [ (s.taxYear, code, b)
            | s <- summaries,
              b <- s.interestBuckets,
              ForeignOrigin code <- [b.origin]
            ]
          eligibleBox3 s =
            let intWht = sum [roundToPence b.withholdingTax | b <- s.interestBuckets]
             in roundToPence s.totalForeignInterest > 0 && s.totalForeignInterest <= 2000 && intWht == 0
          foreignIntSection
            | null foreignIntRows = []
            | otherwise =
                [ "",
                  "  Foreign Interest by Country (SA106 Page F2):"
                ]
                  ++ renderAlignedTableWithIndent
                    "    "
                    [False, False, True, True]
                    ["Tax Year", "Country (Col A)", "Gross (Col B)", "Foreign Tax (Col C)"]
                    [ [ formatTaxYear ty,
                        formatHmrcCountry code,
                        formatMoney targetCurrency b.cashAmount,
                        formatMoney targetCurrency b.withholdingTax
                      ]
                    | (ty, code, b) <- foreignIntRows
                    ]
                    Nothing
                  ++ [ "  (Note: untaxed foreign interest <= £2,000 can go in SA100 TR3 Box 3 if SA106 is not otherwise needed)"
                     | sterling && any eligibleBox3 summaries
                     ]
          exceeds15Pct b =
            let gross = b.cashAmount + b.eriAmount
             in gross > 0 && roundToPence b.withholdingTax > roundToPence (gross * (15 / 100)) + (1 / 100)
          highWhtCountries =
            nubOrd
              [ formatHmrcCountry code
              | (_, code, b) <- foreignDivRows ++ foreignIntRows,
                exceeds15Pct b
              ]
          highWhtNote
            | null highWhtCountries = []
            | otherwise =
                [ "  (Note: foreign tax exceeds 15% of gross on "
                    <> T.intercalate ", " highWhtCountries
                    <> " — FTCR on SA106 is capped at the UK DTA treaty rate)"
                ]
          unclassNote
            | hasUnclass =
                [ "  (Tip: tag dividend rows with '; isin:...' or '; country:...' to classify UK vs. foreign SA106)"
                ]
            | otherwise = []
       in tableLines
            ++ tr3DomesticNote
            ++ tr3Box6Note
            ++ foreignDivSection
            ++ foreignIntSection
            ++ highWhtNote
            ++ unclassNote
            ++ [""]

renderWarningsSection :: [JournalWarning] -> [Text]
renderWarningsSection [] = []
renderWarningsSection warns =
  "" : "Warnings:" : ["  - " <> formatJournalWarning w | w <- warns]

-- | Render a plain-text UK CGT report across a portfolio of one or more commodities,
-- applying any resolved offshore-fund ERI cost uplifts, displaying current market
-- values and unrealised gains/losses on non-empty final Section 104 pools when
-- @valuations@ are available, optionally including an income summary when
-- @includeIncome@ is 'True', and appending any structured 'JournalWarning's.
renderPortfolioTextReportWithIncomeAndWarnings ::
  [Text] ->
  Text ->
  Map Text MarketValuation ->
  [ResolvedEri] ->
  Bool ->
  [IncomeEntry] ->
  [JournalWarning] ->
  [CgtRow] ->
  Either String [Text]
renderPortfolioTextReportWithIncomeAndWarnings requestedComms targetCurrency valuations eris includeIncome incomeEntries warns rows =
  case calculatePortfolioCgtWithEri requestedComms eris rows of
    Left err -> Left (formatCalcError err)
    Right report
      | null report.commodities ->
          let title = "UK Capital Gains Tax Report"
              underline = T.replicate (T.length title) "="
              incomeSection = renderIncomeSummarySection targetCurrency includeIncome incomeEntries report.eriEvents
              warningsSection = renderWarningsSection warns
           in Right $
                [ title,
                  underline,
                  "",
                  "No non-currency commodities found in matched accounts."
                ]
                  ++ (if null incomeSection then [] else "" : incomeSection)
                  ++ warningsSection
      | otherwise ->
          let headerLines =
                case report.commodities of
                  [singleComm] ->
                    let title = "UK Capital Gains Tax Report: " <> singleComm
                     in [title, T.replicate (T.length title) "="]
                  manyComms ->
                    let title = "UK Capital Gains Tax Report"
                     in [title, T.replicate (T.length title) "="] ++ wrapCommodityHeader manyComms
              overviewSection
                | length report.taxYears > 1 = renderPortfolioOverviewTable targetCurrency report.taxYears
                | otherwise = []
              disposalYears = [ptys.taxYear | ptys <- report.taxYears]
              orphanActions =
                [ ca
                | ca <- report.corporateActions,
                  taxYearOf (corporateActionDate ca) `notElem` disposalYears
                ]
              orphanActionsSection
                | null orphanActions = []
                | otherwise =
                    ["Corporate actions (in tax years without disposals):"]
                      ++ map (formatCorporateAction targetCurrency) orphanActions
                      ++ [""]
              orphanEris =
                [ e
                | e <- report.eriEvents,
                  taxYearOf e.distributionDate `notElem` disposalYears
                ]
              orphanErisSection = renderOrphanErisSection targetCurrency orphanEris
              incomeSection = renderIncomeSummarySection targetCurrency includeIncome incomeEntries report.eriEvents
              body
                | null report.taxYears =
                    ["No disposals recorded.", ""] ++ orphanActionsSection ++ orphanErisSection ++ incomeSection
                | otherwise =
                    overviewSection
                      ++ concatMap
                        (renderPortfolioTaxYear targetCurrency report.corporateActions report.eriEvents)
                        report.taxYears
                      ++ orphanActionsSection
                      ++ orphanErisSection
                      ++ incomeSection
              footerLines = renderFinalPoolsSection targetCurrency valuations report.finalPools
              warningsSection = renderWarningsSection warns
           in Right (headerLines ++ [""] ++ body ++ footerLines ++ warningsSection)

-- | Render a plain-text UK CGT report with optional income summary (without warnings).
renderPortfolioTextReportWithIncome ::
  [Text] ->
  Text ->
  Map Text MarketValuation ->
  [ResolvedEri] ->
  Bool ->
  [IncomeEntry] ->
  [CgtRow] ->
  Either String [Text]
renderPortfolioTextReportWithIncome requestedComms targetCurrency valuations eris includeIncome incomeEntries =
  renderPortfolioTextReportWithIncomeAndWarnings requestedComms targetCurrency valuations eris includeIncome incomeEntries []

-- | Render a plain-text UK CGT report across a portfolio of one or more commodities,
-- applying any resolved offshore-fund ERI cost uplifts and displaying current market
-- values and unrealised gains/losses on non-empty final Section 104 pools when
-- @valuations@ are available.
renderPortfolioTextReportWithDetails ::
  [Text] ->
  Text ->
  Map Text MarketValuation ->
  [ResolvedEri] ->
  [CgtRow] ->
  Either String [Text]
renderPortfolioTextReportWithDetails requestedComms targetCurrency valuations eris =
  renderPortfolioTextReportWithIncome requestedComms targetCurrency valuations eris False []

-- | Render a plain-text UK CGT report across a portfolio of one or more commodities,
-- displaying current market values and unrealised gains/losses on non-empty final
-- Section 104 pools when @valuations@ are available.
renderPortfolioTextReportWithPrices ::
  [Text] ->
  Text ->
  Map Text MarketValuation ->
  [CgtRow] ->
  Either String [Text]
renderPortfolioTextReportWithPrices requestedComms targetCurrency valuations =
  renderPortfolioTextReportWithDetails requestedComms targetCurrency valuations []

-- | Render a plain-text UK CGT report across a portfolio of one or more commodities.
renderPortfolioTextReport :: [Text] -> Text -> [CgtRow] -> Either String [Text]
renderPortfolioTextReport requestedComms targetCurrency =
  renderPortfolioTextReportWithPrices requestedComms targetCurrency Map.empty

-- | Render a plain-text UK CGT report for a single commodity from chronological 'CgtRow's.
renderTextReport :: Text -> Text -> [CgtRow] -> Either String [Text]
renderTextReport commodity =
  renderPortfolioTextReport [commodity]
