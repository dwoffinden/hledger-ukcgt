-- | Plain-text and subtly ANSI-styled UK Capital Gains Tax report rendering (@-o text@).
module Hledger.Ukcgt.Report.Text
  ( TextStyle (..),
    renderPortfolioTextReportStyled,
    renderPortfolioTextReportWithIncomeAndWarnings,
    renderPortfolioTextReportWithIncome,
    renderPortfolioTextReportWithDetails,
    renderPortfolioTextReportWithPrices,
    renderPortfolioTextReport,
    renderTextReport,
  )
where

import Data.Char (isAlpha)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Foldable as F
import Data.Function (on)
import Data.List (groupBy, sortOn, transpose)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, maybeToList)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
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
import Hledger.Ukcgt.Types
  ( CgtRow,
    JournalWarning,
    formatHmrcCountry,
    formatJournalWarning,
    formatOtherHmrcCountry,
  )
import Prettyprinter
  ( Doc,
    LayoutOptions (..),
    PageWidth (..),
    SimpleDocStream (..),
    annotate,
    layoutPretty,
    pretty,
  )
import qualified Prettyprinter.Render.Text as RenderText
import System.Console.ANSI
  ( Color (..),
    ColorIntensity (..),
    ConsoleIntensity (..),
    ConsoleLayer (..),
    SGR (..),
    setSGRCode,
  )
import Text.Printf (printf)

-- | Semantic terminal styling annotations for @-o text@ reports.
-- Kept deliberately subtle and strictly within standard 16-colour + intensity attributes
-- (including theme-safe 'FaintIntensity' dim) so light and dark terminal themes remain legible.
--
-- TODO: Switch from our custom 'renderAnsiStrict' 'SimpleDocStream' interpreter to
-- @prettyprinter-ansi-terminal@ once upstream @AnsiStyle@ supports @FaintIntensity@ (@SGR 2@).
data TextStyle
  = StyleBold
  | StyleDim
  | StyleGain
  | StyleLoss
  | StyleWarning
  deriving (Eq, Show)

styleToSgr :: TextStyle -> [SGR]
styleToSgr StyleBold = [SetConsoleIntensity BoldIntensity]
styleToSgr StyleDim = [SetConsoleIntensity FaintIntensity]
styleToSgr StyleGain = [SetColor Foreground Dull Green]
styleToSgr StyleLoss = [SetColor Foreground Dull Red]
styleToSgr StyleWarning = [SetConsoleIntensity BoldIntensity, SetColor Foreground Dull Yellow]

renderDocLine :: Bool -> Doc TextStyle -> Text
renderDocLine False = RenderText.renderStrict . layoutPretty (LayoutOptions Unbounded)
renderDocLine True = renderAnsiStrict . layoutPretty (LayoutOptions Unbounded)

renderAnsiStrict :: SimpleDocStream TextStyle -> Text
renderAnsiStrict = TL.toStrict . TB.toLazyText . go []
  where
    sgrForStack [] = TB.fromString (setSGRCode [Reset])
    sgrForStack stk =
      TB.fromString (setSGRCode (Reset : concatMap styleToSgr (reverse stk)))

    go _ SFail = mempty
    go _ SEmpty = mempty
    go stk (SChar c rest) = TB.singleton c <> go stk rest
    go stk (SText _ t rest) = TB.fromText t <> go stk rest
    go stk (SLine i rest) = TB.singleton '\n' <> TB.fromText (T.replicate i " ") <> go stk rest
    go stk (SAnnPush st rest) =
      TB.fromString (setSGRCode (styleToSgr st)) <> go (st : stk) rest
    go stk (SAnnPop rest) =
      let stk' = drop 1 stk
       in sgrForStack stk' <> go stk' rest

plain :: Text -> Doc TextStyle
plain = pretty

styledText :: Maybe TextStyle -> Text -> Doc TextStyle
styledText Nothing t = pretty t
styledText (Just st) t
  | T.null t = mempty
  | otherwise = annotate st (pretty t)

boldDoc :: Text -> Doc TextStyle
boldDoc = styledText (Just StyleBold)

dimDoc :: Text -> Doc TextStyle
dimDoc = styledText (Just StyleDim)

warnDoc :: Text -> Doc TextStyle
warnDoc = styledText (Just StyleWarning)

gainStyle :: Rational -> Maybe TextStyle
gainStyle amt
  | roundToPence amt > 0 = Just StyleGain
  | otherwise = Nothing

lossStyle :: Rational -> Maybe TextStyle
lossStyle amt
  | roundToPence amt > 0 = Just StyleLoss
  | otherwise = Nothing

signedStyle :: Rational -> Maybe TextStyle
signedStyle amt
  | roundToPence amt > 0 = Just StyleGain
  | roundToPence amt < 0 = Just StyleLoss
  | otherwise = Nothing

formatUnitRateDoc :: Text -> Rational -> Rational -> Doc TextStyle
formatUnitRateDoc targetCurrency totalAmount qty
  | qty <= 0 = mempty
  | otherwise = dimDoc (" [@ " <> formatMoney targetCurrency (totalAmount / qty) <> "/share]")

formatSignedMoney :: Text -> Rational -> Text
formatSignedMoney targetCurrency amount
  | roundToPence amount > 0 = "+" <> formatMoney targetCurrency amount
  | otherwise = formatMoney targetCurrency amount

formatPoolDoc :: Text -> Text -> S104Pool -> Doc TextStyle
formatPoolDoc commodity targetCurrency pool =
  plain
    ( formatShareQty pool.qty
        <> " "
        <> commodity
        <> " (cost "
        <> formatMoney targetCurrency pool.cost
        <> ")"
    )
    <> formatUnitRateDoc targetCurrency pool.cost pool.qty

formatCorporateAction :: Text -> CorporateAction -> Doc TextStyle
formatCorporateAction targetCurrency (RestructuringAction r) =
  let ratio = r.newQty / r.oldQty
      n = numerator ratio
      d = denominator ratio
      kindLabel
        | ratio > 1 = "split"
        | ratio < 1 = "consolidation"
        | otherwise = "restructuring"
   in plain
        ( "  - "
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
        )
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
   in plain
        ( "  - "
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
        )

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

formatEriEvent :: Text -> Text -> EriDetails -> Doc TextStyle
formatEriEvent indent targetCurrency e =
  let rateText
        | e.originalCurrency == targetCurrencyIsoCode targetCurrency =
            formatCurrencyRate targetCurrency e.eriPerUnitTarget
        | otherwise =
            formatCurrencyRate e.originalCurrency e.eriPerUnitOriginal
              <> " -> "
              <> formatCurrencyRate targetCurrency e.eriPerUnitTarget
   in plain
        ( indent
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
        )

data StyledCell = StyledCell
  { text :: Text,
    style :: Maybe TextStyle
  }

plainCell :: Text -> StyledCell
plainCell t = StyledCell {text = t, style = Nothing}

styledCell :: Maybe TextStyle -> Text -> StyledCell
styledCell st t = StyledCell {text = t, style = st}

joinWithGap :: [Doc TextStyle] -> Doc TextStyle
joinWithGap [] = mempty
joinWithGap (d : ds) = F.foldl' (\acc x -> acc <> plain "   " <> x) d ds

renderAlignedTableWithIndent ::
  Text ->
  [Bool] ->
  [Text] ->
  [[StyledCell]] ->
  Maybe [StyledCell] ->
  [Doc TextStyle]
renderAlignedTableWithIndent indent aligns headers rows mFooterRow =
  let headerCells = map plainCell headers
      allRows = headerCells : rows ++ maybeToList mFooterRow
      colWidths = map (F.foldl' max 0 . map (T.length . (.text))) (transpose allRows)
      totalRuleWidth
        | null colWidths = 0
        | otherwise = sum colWidths + 3 * (length colWidths - 1)
      sepRow = plain indent <> dimDoc (T.replicate totalRuleWidth "─")
      formatRow wrapRow cells =
        let indexed = zip [1 :: Int ..] (zip3 aligns colWidths cells)
            nonEmptyIdxs = [idx | (idx, (_, _, c)) <- indexed, not (T.null c.text)]
         in case nonEmptyIdxs of
              [] -> mempty
              _ ->
                let lastIdx = F.foldl' max 0 nonEmptyIdxs
                    active = take lastIdx indexed
                    renderCol (idx, (isRight, w, c))
                      | isRight = pad <> body
                      | idx == lastIdx = body
                      | otherwise = body <> pad
                      where
                        pad = plain (T.replicate (max 0 (w - T.length c.text)) " ")
                        body = styledText c.style c.text
                 in plain indent <> wrapRow (joinWithGap (map renderCol active))
      footerDocs = case mFooterRow of
        Nothing -> []
        Just fRow -> [sepRow, formatRow (annotate StyleBold) fRow]
   in [formatRow (annotate StyleBold) headerCells, sepRow]
        ++ map (formatRow id) rows
        ++ footerDocs

renderAlignedTable :: [Bool] -> [Text] -> [[StyledCell]] -> Maybe [StyledCell] -> [Doc TextStyle]
renderAlignedTable = renderAlignedTableWithIndent "  "

renderPortfolioOverviewTable :: Text -> [PortfolioTaxYearSummary] -> [Doc TextStyle]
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
              | not (isSterling targetCurrency) = styledCell (Just StyleDim) "n/a"
              | otherwise =
                  maybe
                    (styledCell (Just StyleDim) "unknown")
                    (plainCell . formatMoney targetCurrency)
                    ptys.taxableGain
         in [ plainCell (formatTaxYear ptys.taxYear),
              plainCell (T.pack (show ptys.disposalCount)),
              plainCell (formatMoney targetCurrency ptys.grossProceeds),
              plainCell (formatMoney targetCurrency ptys.allowableCosts),
              styledCell (gainStyle ptys.totalGains) (formatMoney targetCurrency ptys.totalGains),
              styledCell (lossStyle ptys.totalLosses) (formatMoney targetCurrency ptys.totalLosses),
              styledCell (signedStyle ptys.netGain) (formatMoney targetCurrency ptys.netGain),
              taxableCell
            ]
   in (boldDoc "Overview Across Tax Years:" : renderAlignedTable aligns headers (map mkRow summaries) Nothing)
        ++ [mempty]

renderDisposal :: Text -> (Int, MatchedDisposal) -> [Doc TextStyle]
renderDisposal targetCurrency (idx, disp) =
  let dispCostsSuffix
        | roundToPence disp.disposalCosts == 0 = ""
        | otherwise = " (disposal costs: " <> formatMoney targetCurrency disp.disposalCosts <> ")"
      headerLine =
        plain
          ( "  "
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
          )
          <> formatUnitRateDoc targetCurrency disp.grossProceeds disp.qty
      matchLines =
        [ plain
            ( "       - "
                <> formatMatchRule piece.rule
                <> ": "
                <> formatShareQty piece.qty
                <> " "
                <> disp.commodity
                <> " (cost "
                <> formatMoney targetCurrency piece.acquisitionCost
                <> ")"
            )
            <> formatUnitRateDoc targetCurrency piece.acquisitionCost piece.qty
        | piece <- disp.matches
        ]
      gl = disposalGainLoss disp
      glDoc
        | roundToPence gl < 0 =
            styledText (Just StyleLoss) ("Loss: " <> formatMoney targetCurrency (negate gl))
        | otherwise =
            styledText (gainStyle gl) ("Gain: " <> formatMoney targetCurrency gl)
      costGainLine =
        plain
          ( "     Allowable cost: "
              <> formatMoney targetCurrency (disposalAllowableCost disp)
              <> " | "
          )
          <> glDoc
      poolAfterLine =
        plain "     S104 pool after: " <> formatPoolDoc disp.commodity targetCurrency disp.poolAfter
   in [headerLine, plain "     Matched:"] ++ matchLines ++ [costGainLine, poolAfterLine]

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

formatCrossYearBnbNote :: Text -> TaxYear -> CommodityYearPool -> [Doc TextStyle]
formatCrossYearBnbNote indent ty cyp
  | cyp.physicalClosingQty /= cyp.closingPool.qty =
      let diff = abs (cyp.closingPool.qty - cyp.physicalClosingQty)
          endDayText = T.pack (show (taxYearEnd ty))
       in [ plain indent
              <> dimDoc
                ( "(held on "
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
                )
          ]
  | otherwise = []

renderAllowanceInfo :: Text -> PortfolioTaxYearSummary -> (Text, Text, [Doc TextStyle])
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
            [plain "  " <> dimDoc "(* assuming no other chargeable disposals or losses)"]
          )
        _ ->
          ( "unknown (outside 2008/09-2026/27)",
            "unknown",
            []
          )

renderClosingPools :: Text -> TaxYear -> [CommodityYearPool] -> [Doc TextStyle]
renderClosingPools targetCurrency ty [cyp] =
  (plain "  Closing S104 pool:    " <> formatPoolDoc cyp.commodity targetCurrency cyp.closingPool)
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
        (plain "    - " <> formatPoolDoc cyp.commodity targetCurrency cyp.closingPool)
          : formatCrossYearBnbNote "      " ty cyp
   in plain "  Closing S104 pools:" : concatMap renderOnePool shown

dimNoteLine :: Text -> Doc TextStyle
dimNoteLine msg = plain "  " <> dimDoc msg

renderPortfolioTaxYear :: Text -> [CorporateAction] -> [EriDetails] -> PortfolioTaxYearSummary -> [Doc TextStyle]
renderPortfolioTaxYear targetCurrency allActions allEris ptys =
  let sterling = isSterling targetCurrency
      yearHeader =
        boldDoc
          ( "=== Tax Year "
              <> formatTaxYear ptys.taxYear
              <> " ("
              <> T.pack (show (taxYearStart ptys.taxYear))
              <> " to "
              <> T.pack (show (taxYearEnd ptys.taxYear))
              <> ") ==="
          )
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
        F.foldl'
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
      padVal mStyle v =
        plain (T.replicate (max 0 (valWidth - T.length v)) " ") <> styledText mStyle v
      fmtField label mValStyle val mTag =
        let labelPad = label <> T.replicate (max 1 (22 - T.length label)) " "
            tagDoc = case mTag of
              Just tag | sterling && not (T.null tag) -> plain "   " <> dimDoc tag
              _ -> mempty
         in plain ("  " <> labelPad) <> padVal mValStyle val <> tagDoc
      fmtProseField label prose =
        let labelPad = label <> T.replicate (max 1 (22 - T.length label)) " "
         in plain ("  " <> labelPad) <> dimDoc prose
      postBudgetNote
        | sterling = "(post-Budget rate period) [Box 51]"
        | otherwise = "(post-Budget rate period)"
      fmtSubField label mValStyle val note =
        let labelPad = label <> T.replicate (max 1 (20 - T.length label)) " "
         in plain ("    " <> labelPad) <> padVal mValStyle val <> plain "   " <> dimDoc note
      budgetSplitLines
        | ptys.taxYear == TaxYear 2024 && ptys.totalGains > 0 =
            [ fmtSubField "to 29 Oct 2024:" Nothing preGainVal "(pre-Budget rate period)",
              fmtSubField "from 30 Oct 2024:" Nothing postGainVal postBudgetNote
            ]
        | otherwise = []
      budgetLossSplitLines
        | ptys.taxYear == TaxYear 2024 && ptys.totalLosses > 0 =
            [ fmtSubField "to 29 Oct 2024:" Nothing preLossVal "(pre-Budget rate period)",
              fmtSubField "from 30 Oct 2024:" Nothing postLossVal postBudgetNote
            ]
        | otherwise = []
      sa108Heading
        | sterling = boldDoc "SA108 Summary:"
        | otherwise = boldDoc "Capital Gains Summary:"
      sa108NoteLines =
        [ dimNoteLine "(Boxes 23-27: listed shares & securities; whole £: round proceeds/gains down, costs/losses up)"
        | sterling
        ]
      proceedsThresholdLines =
        case (sterling, ptys.taxableGain, sa108ProceedsThreshold ptys.taxYear) of
          (True, Just 0, Just thresh)
            | ptys.grossProceeds > thresh ->
                let threshDesc
                      | ptys.taxYear >= TaxYear 2023 = formatMoney targetCurrency thresh
                      | otherwise = formatMoney targetCurrency thresh <> " (4x AEA)"
                 in [ dimNoteLine
                        ( "(Note: SA108 still required if in Self Assessment — disposal proceeds exceed "
                            <> threshDesc
                            <> ")"
                        )
                    ]
          _ -> []
      closingPoolsLines = renderClosingPools targetCurrency ptys.taxYear ptys.closingPools
      lossNoteLines =
        [ dimNoteLine
            ( "(Net loss of "
                <> formatMoney targetCurrency (negate ptys.netGain)
                <> " available to claim/carry forward; prior-year losses are not deducted above)"
            )
        | roundToPence ptys.netGain < 0
        ]
      roundingNoteLines =
        [ dimNoteLine "(Note: year totals sum exact unrounded figures before rounding to pence)"
        | hasPortfolioPennyRoundingDrift ptys
        ]
      aeaLine
        | hasKnownAea = fmtField "Annual Exempt Amount:" Nothing aeaText Nothing
        | otherwise = fmtProseField "Annual Exempt Amount:" aeaText
      taxableLine
        | hasKnownAea = fmtField "Taxable gain*:" Nothing taxableText Nothing
        | otherwise = fmtProseField "Taxable gain*:" taxableText
      summaryLines =
        [ yearHeader,
          sa108Heading,
          fmtField "Disposals:" Nothing disposalsVal (Just "[Box 23]"),
          fmtField "Disposal proceeds:" Nothing proceedsVal (Just "[Box 24]"),
          fmtField "Allowable costs:" Nothing costsVal (Just "[Box 25]"),
          fmtField "Gains before losses:" (gainStyle ptys.totalGains) gainsVal (Just "[Box 26]")
        ]
          ++ budgetSplitLines
          ++ [fmtField "Losses in the year:" (lossStyle ptys.totalLosses) lossesVal (Just "[Box 27]")]
          ++ budgetLossSplitLines
          ++ sa108NoteLines
          ++ proceedsThresholdLines
          ++ roundingNoteLines
          ++ [ mempty,
               boldDoc "Tax Summary & Closing Pools:",
               fmtField "Net gain/loss:" (signedStyle ptys.netGain) netVal Nothing,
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
            [mempty, boldDoc "Corporate actions:"]
              ++ map (formatCorporateAction targetCurrency) yearActions
      yearEris = [e | e <- allEris, taxYearOf e.distributionDate == ptys.taxYear]
      eriSection
        | null yearEris = []
        | otherwise =
            [ mempty,
              boldDoc ("Excess Reported Income (taxable as income in " <> formatTaxYear ptys.taxYear <> "):")
            ]
              ++ map (formatEriEvent "  " targetCurrency) yearEris
              ++ [ plain
                     ( "  Total ERI for "
                         <> formatTaxYear ptys.taxYear
                         <> ": "
                         <> formatMoney targetCurrency (sum [e.totalEri | e <- yearEris])
                     )
                 ]
      disposalBlocks =
        concatMap (renderDisposal targetCurrency) (zip [1 :: Int ..] ptys.disposals)
   in summaryLines
        ++ corporateActionSection
        ++ eriSection
        ++ [mempty, boldDoc "Disposals:"]
        ++ disposalBlocks
        ++ [mempty]

wrapCommodityHeader :: [Text] -> [Doc TextStyle]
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
        t0 : rest -> map plain (stepLines rest (prefix <> t0))

renderFinalPoolsSection :: Text -> Map Text MarketValuation -> [(Text, S104Pool)] -> [Doc TextStyle]
renderFinalPoolsSection targetCurrency valuations finalPools =
  case finalPools of
    [(comm, pool)] ->
      let baseLine = boldDoc "Final Section 104 pool:" <> plain " " <> formatPoolDoc comm targetCurrency pool
          mktLines = case Map.lookup comm valuations of
            Just val
              | pool.qty > 0 ->
                  let mktValue = pool.qty * val.unitPrice
                      unrealised = mktValue - pool.cost
                   in [ plain ("  Market value: " <> formatMoney targetCurrency mktValue)
                          <> dimDoc
                            ( " [@ "
                                <> formatMoney targetCurrency val.unitPrice
                                <> "/share on "
                                <> T.pack (show val.priceDate)
                                <> "]"
                            )
                          <> plain " | Unrealised gain/loss: "
                          <> styledText (signedStyle unrealised) (formatSignedMoney targetCurrency unrealised)
                      ]
            _ -> []
       in baseLine : mktLines
    manyPools ->
      let nonZeroPools = [(c, p) | (c, p) <- manyPools, p.qty > 0]
          hasAnyValuation = any (\(c, _) -> Map.member c valuations) nonZeroPools
       in if null nonZeroPools
            then [boldDoc "Final Section 104 pools:" <> plain " none (all holdings disposed)"]
            else
              if not hasAnyValuation
                then
                  boldDoc "Final Section 104 pools:"
                    : [ plain "  - " <> formatPoolDoc comm targetCurrency pool
                      | (comm, pool) <- nonZeroPools
                      ]
                else renderValuedPoolsTable targetCurrency valuations nonZeroPools

renderValuedPoolsTable :: Text -> Map Text MarketValuation -> [(Text, S104Pool)] -> [Doc TextStyle]
renderValuedPoolsTable targetCurrency valuations nonZeroPools =
  let aligns = [False, True, True, True, True, True, True]
      headers = ["Asset", "Units", "Cost", "Avg Cost", "Value", "Price (Date)", "Unrealised"]
      dimCell = styledCell (Just StyleDim)
      mkRow (comm, pool) =
        let avgCost = formatMoney targetCurrency (pool.cost / pool.qty)
         in case Map.lookup comm valuations of
              Nothing ->
                [ plainCell comm,
                  plainCell (formatShareQty pool.qty),
                  plainCell (formatMoney targetCurrency pool.cost),
                  plainCell avgCost,
                  dimCell "n/a",
                  dimCell "n/a",
                  dimCell "n/a"
                ]
              Just val ->
                let mktVal = pool.qty * val.unitPrice
                    unreal = mktVal - pool.cost
                    priceWithDate =
                      formatMoney targetCurrency val.unitPrice
                        <> " ("
                        <> T.pack (show val.priceDate)
                        <> ")"
                 in [ plainCell comm,
                      plainCell (formatShareQty pool.qty),
                      plainCell (formatMoney targetCurrency pool.cost),
                      plainCell avgCost,
                      plainCell (formatMoney targetCurrency mktVal),
                      plainCell priceWithDate,
                      styledCell (signedStyle unreal) (formatSignedMoney targetCurrency unreal)
                    ]
      totalCost = sum [p.cost | (_, p) <- nonZeroPools]
      pricedFigures =
        [ (p.qty * val.unitPrice, p.qty * val.unitPrice - p.cost)
        | (c, p) <- nonZeroPools,
          Just val <- [Map.lookup c valuations]
        ]
      unpricedComms = [c | (c, _) <- nonZeroPools, not (Map.member c valuations)]
      star = if null unpricedComms then "" else "*"
      totalUnreal = sum (map snd pricedFigures)
      mTotalRow
        | length nonZeroPools > 1 =
            Just
              [ plainCell "Total",
                plainCell "",
                plainCell (formatMoney targetCurrency totalCost),
                plainCell "",
                plainCell (formatMoney targetCurrency (sum (map fst pricedFigures)) <> star),
                plainCell "",
                styledCell (signedStyle totalUnreal) (formatSignedMoney targetCurrency totalUnreal <> star)
              ]
        | otherwise = Nothing
      footnoteLines =
        [ dimNoteLine ("(* excludes unpriced holdings: " <> T.intercalate ", " unpricedComms <> ")")
        | length nonZeroPools > 1 && not (null unpricedComms)
        ]
   in boldDoc "Final Section 104 pools:"
        : renderAlignedTable aligns headers (map mkRow nonZeroPools) mTotalRow
        ++ footnoteLines

renderOrphanErisSection :: Text -> [EriDetails] -> [Doc TextStyle]
renderOrphanErisSection _ [] = []
renderOrphanErisSection targetCurrency orphanEris =
  let grouped =
        groupBy ((==) `on` (taxYearOf . (.distributionDate))) $
          sortOn (\e -> (taxYearOf e.distributionDate, e.distributionDate, e.commodity)) orphanEris
      renderGroup [] = []
      renderGroup grp@(firstE : _) =
        let ty = taxYearOf firstE.distributionDate
         in plain ("  Tax Year " <> formatTaxYear ty <> ":")
              : map (formatEriEvent "    " targetCurrency) grp
              ++ [ plain
                     ( "    Total ERI for "
                         <> formatTaxYear ty
                         <> ": "
                         <> formatMoney targetCurrency (sum [e.totalEri | e <- grp])
                     )
                 ]
   in (boldDoc "Excess Reported Income (in tax years without disposals):" : concatMap renderGroup grouped)
        ++ [mempty]

renderIncomeSummarySection :: Text -> Bool -> [IncomeEntry] -> [EriDetails] -> [Doc TextStyle]
renderIncomeSummarySection _ False _ _ = []
renderIncomeSummarySection targetCurrency True entries eris =
  case aggregateTaxYearIncome entries eris of
    [] ->
      [ boldDoc "Income Summary (Dividends, ERI & Interest):",
        plain "  No matched dividend, ERI, or interest income recorded.",
        mempty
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
                [plainCell (formatMoney targetCurrency s.totalUkInterest) | hasUkInt || hasForeignInt]
                  ++ [plainCell (formatMoney targetCurrency s.totalForeignInterest) | hasForeignInt]
                  ++ [plainCell (formatMoney targetCurrency s.totalUnclassifiedInterest) | hasUnclassInt]
            | hasUkInt && not hasUnclassInt = [plainCell (formatMoney targetCurrency s.totalUkInterest)]
            | otherwise = [plainCell (formatMoney targetCurrency s.totalInterest)]
          headers =
            ["Tax Year", "UK Divs", "Foreign Divs", "ERI"]
              ++ ["Other Divs" | hasUnclass]
              ++ ["Total Divs"]
              ++ ["Foreign WHT" | hasWht]
              ++ interestHeaders
          aligns = False : replicate (length headers - 1) True
          mkRow s =
            [ plainCell (formatTaxYear s.taxYear),
              plainCell (formatMoney targetCurrency s.totalUkDividends),
              plainCell (formatMoney targetCurrency s.totalForeignDividendsCash),
              plainCell (formatMoney targetCurrency s.totalForeignDividendsEri)
            ]
              ++ [plainCell (formatMoney targetCurrency s.totalUnclassifiedDividends) | hasUnclass]
              ++ [plainCell (formatMoney targetCurrency s.totalDividends)]
              ++ [plainCell (formatMoney targetCurrency s.totalWithholdingTax) | hasWht]
              ++ interestCells s
          tableLines =
            boldDoc "Income Summary (Dividends, ERI & Interest):"
              : renderAlignedTable aligns headers (map mkRow summaries) Nothing
          hasAnyUkDiv = any (\s -> roundToPence s.totalUkDividends /= 0) summaries
          hasAnyDomesticInt =
            any (\s -> roundToPence (s.totalUkInterest + s.totalUnclassifiedInterest) /= 0) summaries
          tr3DomesticNote =
            [ dimNoteLine "(SA100 TR3: UK Divs -> Box 4 shares / Box 5 AUTs & OEICs; untaxed UK interest -> Box 2)"
            | sterling && (hasAnyUkDiv || hasAnyDomesticInt)
            ]
          eligibleBox6 s =
            let forDivGross = s.totalForeignDividendsCash + s.totalForeignDividendsEri
                divWht = sum [roundToPence b.withholdingTax | b <- s.dividendBuckets]
             in roundToPence forDivGross > 0 && forDivGross <= 500 && divWht == 0
          tr3Box6Note =
            [ dimNoteLine "(Note: foreign dividends <= £500 with no WHT can go in SA100 TR3 Box 6 if SA106 is not otherwise needed)"
            | sterling && any eligibleBox6 summaries
            ]
          foreignLabel (ForeignOrigin c) = Just (formatHmrcCountry c)
          foreignLabel (OtherForeignOrigin prefix) = Just (formatOtherHmrcCountry prefix)
          foreignLabel _ = Nothing
          foreignDivRows =
            sortOn
              (\(ty, label, _) -> (ty, label))
              [ (s.taxYear, label, b)
              | s <- summaries,
                b <- s.dividendBuckets,
                Just label <- [foreignLabel b.origin]
              ]
          foreignDivSection
            | null foreignDivRows = []
            | otherwise =
                [ mempty,
                  plain "  " <> boldDoc "Foreign Dividends & ERI by Country (SA106 Page F2):"
                ]
                  ++ renderAlignedTableWithIndent
                    "    "
                    [False, False, True, True, True, True]
                    ["Tax Year", "Country (Col A)", "Cash Divs", "ERI", "Gross (Col B)", "Foreign Tax (Col C)"]
                    [ map
                        plainCell
                        [ formatTaxYear ty,
                          label,
                          formatMoney targetCurrency b.cashAmount,
                          formatMoney targetCurrency b.eriAmount,
                          formatMoney targetCurrency (b.cashAmount + b.eriAmount),
                          formatMoney targetCurrency b.withholdingTax
                        ]
                    | (ty, label, b) <- foreignDivRows
                    ]
                    Nothing
          foreignIntRows =
            sortOn
              (\(ty, label, _) -> (ty, label))
              [ (s.taxYear, label, b)
              | s <- summaries,
                b <- s.interestBuckets,
                Just label <- [foreignLabel b.origin]
              ]
          eligibleBox3 s =
            let intWht = sum [roundToPence b.withholdingTax | b <- s.interestBuckets]
             in roundToPence s.totalForeignInterest > 0 && s.totalForeignInterest <= 2000 && intWht == 0
          foreignIntSection
            | null foreignIntRows = []
            | otherwise =
                [ mempty,
                  plain "  " <> boldDoc "Foreign Interest by Country (SA106 Page F2):"
                ]
                  ++ renderAlignedTableWithIndent
                    "    "
                    [False, False, True, True]
                    ["Tax Year", "Country (Col A)", "Gross (Col B)", "Foreign Tax (Col C)"]
                    [ map
                        plainCell
                        [ formatTaxYear ty,
                          label,
                          formatMoney targetCurrency b.cashAmount,
                          formatMoney targetCurrency b.withholdingTax
                        ]
                    | (ty, label, b) <- foreignIntRows
                    ]
                    Nothing
                  ++ [ dimNoteLine "(Note: untaxed foreign interest <= £2,000 can go in SA100 TR3 Box 3 if SA106 is not otherwise needed)"
                     | sterling && any eligibleBox3 summaries
                     ]
          exceeds15Pct b =
            let gross = b.cashAmount + b.eriAmount
             in gross > 0 && roundToPence b.withholdingTax > roundToPence (gross * (15 / 100)) + (1 / 100)
          highWhtCountries =
            nubOrd
              [ label
              | (_, label, b) <- foreignDivRows ++ foreignIntRows,
                exceeds15Pct b
              ]
          highWhtNote
            | null highWhtCountries = []
            | otherwise =
                [ dimNoteLine
                    ( "(Note: foreign tax exceeds 15% of gross on "
                        <> T.intercalate ", " highWhtCountries
                        <> " — FTCR on SA106 is capped at the UK DTA treaty rate)"
                    )
                ]
          unclassNote =
            [ dimNoteLine "(Tip: tag dividend rows with '; isin:...' or '; country:...' to classify UK vs. foreign SA106)"
            | hasUnclass
            ]
       in tableLines
            ++ tr3DomesticNote
            ++ tr3Box6Note
            ++ foreignDivSection
            ++ foreignIntSection
            ++ highWhtNote
            ++ unclassNote
            ++ [mempty]

renderWarningsSection :: [JournalWarning] -> [Doc TextStyle]
renderWarningsSection [] = []
renderWarningsSection warns =
  mempty
    : warnDoc "Warnings:"
    : [plain "  " <> warnDoc "-" <> plain (" " <> formatJournalWarning w) | w <- warns]

-- | Render a UK CGT report across a portfolio of one or more commodities, optionally
-- emitting subtle ANSI terminal styling (@useColor = True@) for interactive terminal viewing.
renderPortfolioTextReportStyled ::
  Bool ->
  [Text] ->
  Text ->
  Map Text MarketValuation ->
  [ResolvedEri] ->
  Bool ->
  [IncomeEntry] ->
  [JournalWarning] ->
  [CgtRow] ->
  Either String [Text]
renderPortfolioTextReportStyled useColor requestedComms targetCurrency valuations eris includeIncome incomeEntries warns rows =
  map (renderDocLine useColor)
    <$> buildPortfolioTextReportDocs requestedComms targetCurrency valuations eris includeIncome incomeEntries warns rows

buildPortfolioTextReportDocs ::
  [Text] ->
  Text ->
  Map Text MarketValuation ->
  [ResolvedEri] ->
  Bool ->
  [IncomeEntry] ->
  [JournalWarning] ->
  [CgtRow] ->
  Either String [Doc TextStyle]
buildPortfolioTextReportDocs requestedComms targetCurrency valuations eris includeIncome incomeEntries warns rows =
  case calculatePortfolioCgtWithEri requestedComms eris rows of
    Left err -> Left (formatCalcError err)
    Right report
      | null report.commodities ->
          let title = "UK Capital Gains Tax Report"
              underline = dimDoc (T.replicate (T.length title) "=")
              incomeSection = renderIncomeSummarySection targetCurrency includeIncome incomeEntries report.eriEvents
              warningsSection = renderWarningsSection warns
           in Right $
                [ boldDoc title,
                  underline,
                  mempty,
                  plain "No non-currency commodities found in matched accounts."
                ]
                  ++ (if null incomeSection then [] else mempty : incomeSection)
                  ++ warningsSection
      | otherwise ->
          let headerLines =
                case report.commodities of
                  [singleComm] ->
                    let title = "UK Capital Gains Tax Report: " <> singleComm
                     in [boldDoc title, dimDoc (T.replicate (T.length title) "=")]
                  manyComms ->
                    let title = "UK Capital Gains Tax Report"
                     in [boldDoc title, dimDoc (T.replicate (T.length title) "=")] ++ wrapCommodityHeader manyComms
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
                    [boldDoc "Corporate actions (in tax years without disposals):"]
                      ++ map (formatCorporateAction targetCurrency) orphanActions
                      ++ [mempty]
              orphanEris =
                [ e
                | e <- report.eriEvents,
                  taxYearOf e.distributionDate `notElem` disposalYears
                ]
              orphanErisSection = renderOrphanErisSection targetCurrency orphanEris
              incomeSection = renderIncomeSummarySection targetCurrency includeIncome incomeEntries report.eriEvents
              body
                | null report.taxYears =
                    [plain "No disposals recorded.", mempty] ++ orphanActionsSection ++ orphanErisSection ++ incomeSection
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
           in Right (headerLines ++ [mempty] ++ body ++ footerLines ++ warningsSection)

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
renderPortfolioTextReportWithIncomeAndWarnings =
  renderPortfolioTextReportStyled False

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
