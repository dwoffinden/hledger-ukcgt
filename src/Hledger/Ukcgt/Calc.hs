{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hledger.Ukcgt.Calc
  ( -- * Tax Year & Allowances
    TaxYear (..),
    taxYearOf,
    taxYearStart,
    taxYearEnd,
    formatTaxYear,
    annualExemptAmount,

    -- * Core CGT Domain Types
    S104Pool (..),
    emptyPool,
    CorporateAction (..),
    MatchRule (..),
    MatchPiece (..),
    MatchedDisposal (..),
    disposalAcquisitionCost,
    disposalAllowableCost,
    disposalGainLoss,
    TaxYearSummary (..),
    buildTaxYearSummary,
    autumnBudget2024Cutoff,
    gainsBeforeAutumnBudget2024,
    gainsFromAutumnBudget2024,
    CgtReport (..),
    CommodityYearPool (..),
    PortfolioTaxYearSummary (..),
    PortfolioCgtReport (..),
    portfolioGainsBeforeAutumnBudget2024,
    portfolioGainsFromAutumnBudget2024,
    CalcError (..),
    formatCalcError,

    -- * Calculation Engine
    calculateCgt,
    calculatePortfolioCgt,

    -- * Precision & Formatting Helpers
    quantityToRational,
    roundToPence,
    formatMoney,
    formatShareQty,

    -- * Rendering
    renderTextReport,
    renderPortfolioTextReport,
  )
where

import Data.Char (isAlpha)
import Data.Decimal (roundTo)
import Data.List (foldl', groupBy, intercalate, nub, sortOn, transpose)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ratio (denominator, numerator)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, addDays, fromGregorian, toGregorian)
import Hledger.Data.Types (Quantity)
import Hledger.Ukcgt.Types (CgtRow (..), TradeType (..))
import Text.Printf (printf)

-- | UK tax year identified by the calendar year in which it begins.
-- For example, @TaxYear 2025@ runs from @2025-04-06@ to @2026-04-05@ inclusive.
newtype TaxYear = TaxYear {unTaxYear :: Integer}
  deriving (Eq, Ord, Show)

-- | Determine which UK tax year a calendar date falls into.
taxYearOf :: Day -> TaxYear
taxYearOf day =
  let (year, month, dayOfMonth) = toGregorian day
   in if (month, dayOfMonth) < (4, 6)
        then TaxYear (year - 1)
        else TaxYear year

-- | First day of a UK tax year (6 April).
taxYearStart :: TaxYear -> Day
taxYearStart (TaxYear y) = fromGregorian y 4 6

-- | Last day of a UK tax year (5 April of the following calendar year).
taxYearEnd :: TaxYear -> Day
taxYearEnd (TaxYear y) = fromGregorian (y + 1) 4 5

-- | Format a UK tax year in standard @YYYY/YY@ notation (or @YYYY/YYYY@ across a century boundary).
formatTaxYear :: TaxYear -> Text
formatTaxYear (TaxYear y) =
  let nextY = y + 1
      suffix =
        if nextY `mod` 100 == 0
          then show nextY
          else printf "%02d" (nextY `mod` 100)
   in T.pack (show y ++ "/" ++ suffix)

-- | Statutory UK Capital Gains Tax Annual Exempt Amount (AEA) in GBP for individuals,
-- from 2008/09 (when modern Section 104 pooling took effect) onwards.
--
-- Sources:
--   * https://www.gov.uk/guidance/capital-gains-tax-rates-and-allowances#tax-free-allowances-for-capital-gains-tax
--   * Treasury Orders SI 2008/708, 2009/824, 2010/923, 2011/899, 2013/662 and FA 2012 s.34
annualExemptAmountTable :: Map TaxYear Rational
annualExemptAmountTable =
  Map.fromList
    [ (TaxYear 2008, 9600),
      (TaxYear 2009, 10100),
      (TaxYear 2010, 10100),
      (TaxYear 2011, 10600),
      (TaxYear 2012, 10600),
      (TaxYear 2013, 10900),
      (TaxYear 2014, 11000),
      (TaxYear 2015, 11100),
      (TaxYear 2016, 11100),
      (TaxYear 2017, 11300),
      (TaxYear 2018, 11700),
      (TaxYear 2019, 12000),
      (TaxYear 2020, 12300),
      (TaxYear 2021, 12300),
      (TaxYear 2022, 12300),
      (TaxYear 2023, 6000),
      (TaxYear 2024, 3000),
      (TaxYear 2025, 3000),
      (TaxYear 2026, 3000)
    ]

-- | Look up the individual UK CGT Annual Exempt Amount (in GBP) for a given tax year.
-- Returns 'Nothing' for pre-2008/09 tax years or future years not yet legislated.
annualExemptAmount :: TaxYear -> Maybe Rational
annualExemptAmount ty = Map.lookup ty annualExemptAmountTable

-- | Exact state of a Section 104 holding at a point in time.
data S104Pool = S104Pool
  { poolQty :: Rational,
    poolCost :: Rational
  }
  deriving (Eq, Show)

-- | Empty Section 104 pool.
emptyPool :: S104Pool
emptyPool = S104Pool {poolQty = 0, poolCost = 0}

-- | Corporate restructuring (share split or consolidation) applied to the Section 104 pool.
data CorporateAction = CorporateAction
  { caDate :: Day,
    caCommodity :: Text,
    caOldRatio :: Rational,
    caNewRatio :: Rational,
    caOldPoolQty :: Rational,
    caNewPoolQty :: Rational,
    caPoolCost :: Rational
  }
  deriving (Eq, Show)

-- | Statutory share-identification rule under TCGA 1992.
data MatchRule
  = -- | TCGA 1992 s.105(1): matched against acquisitions on the same day.
    SameDay
  | -- | TCGA 1992 s.106A(5): matched against a re-acquisition within the next 30 days.
    BedAndBreakfast Day
  | -- | TCGA 1992 s.104: matched against the Section 104 pool.
    Section104
  deriving (Eq, Show)

-- | A portion of a disposal matched under a single identification rule.
data MatchPiece = MatchPiece
  { mpRule :: MatchRule,
    -- | Quantity matched (in disposal-date share units).
    mpQty :: Rational,
    -- | Apportioned allowable acquisition cost (including acquisition fees and stamp duty).
    mpAcquisitionCost :: Rational
  }
  deriving (Eq, Show)

-- | A same-day aggregated disposal together with its matched acquisition pieces.
data MatchedDisposal = MatchedDisposal
  { mdDate :: Day,
    mdCommodity :: Text,
    mdQty :: Rational,
    -- | Gross disposal proceeds before deducting incidental disposal costs.
    mdGrossProceeds :: Rational,
    -- | Incidental costs of disposal (selling fees and taxes).
    mdDisposalCosts :: Rational,
    -- | Breakdown of how 'mdQty' was matched across 'SameDay', 'BedAndBreakfast', and 'Section104'.
    mdMatches :: [MatchPiece],
    -- | Section 104 pool immediately after processing this disposal on 'mdDate'.
    mdPoolAfter :: S104Pool
  }
  deriving (Eq, Show)

-- | Total allowable acquisition cost across all matched pieces of a disposal.
disposalAcquisitionCost :: MatchedDisposal -> Rational
disposalAcquisitionCost = sum . map mpAcquisitionCost . mdMatches

-- | Total allowable cost of a disposal (acquisition cost plus incidental disposal costs),
-- matching HMRC SA108 reporting.
disposalAllowableCost :: MatchedDisposal -> Rational
disposalAllowableCost md = disposalAcquisitionCost md + mdDisposalCosts md

-- | Chargeable gain (positive) or allowable loss (negative) on a disposal.
disposalGainLoss :: MatchedDisposal -> Rational
disposalGainLoss md = mdGrossProceeds md - disposalAllowableCost md

-- | Aggregated UK CGT figures for a single tax year.
data TaxYearSummary = TaxYearSummary
  { tysTaxYear :: TaxYear,
    tysDisposals :: [MatchedDisposal],
    tysDisposalCount :: Int,
    tysGrossProceeds :: Rational,
    tysAllowableCosts :: Rational,
    -- | Total gains from disposals in the year that produced a gain (before deducting losses).
    tysTotalGains :: Rational,
    -- | Total losses (as a non-negative number) from disposals in the year that produced a loss.
    tysTotalLosses :: Rational,
    -- | Net gain or loss for the year ('tysTotalGains - tysTotalLosses').
    tysNetGain :: Rational,
    -- | Statutory Annual Exempt Amount (if known for this tax year).
    tysAnnualExemptAmount :: Maybe Rational,
    -- | Net gain after deducting the Annual Exempt Amount (floored at 0),
    -- assuming no other commodities or brought-forward losses.
    tysTaxableGainSingleCommodity :: Maybe Rational,
    -- | Section 104 pool at the end of the tax year (5 April).
    tysClosingPool :: S104Pool,
    -- | Physical share balance held at the end of the tax year (5 April).
    -- Differs from 'poolQty tysClosingPool' when a late-year disposal matches forward
    -- via 30-day Bed & Breakfast against an acquisition after 5 April.
    tysPhysicalClosingQty :: Rational
  }
  deriving (Eq, Show)

-- | Date on which Autumn Budget 2024 increased UK CGT main rates (10%/20% -> 18%/24%).
autumnBudget2024Cutoff :: Day
autumnBudget2024Cutoff = fromGregorian 2024 10 30

-- | Gains on disposals in 'TaxYear 2024' before 30 October 2024 (pre-Budget rate period).
gainsBeforeAutumnBudget2024 :: TaxYearSummary -> Rational
gainsBeforeAutumnBudget2024 TaxYearSummary {..} =
  sum
    [ g
    | md <- tysDisposals,
      mdDate md < autumnBudget2024Cutoff,
      let g = disposalGainLoss md,
      g > 0
    ]

-- | Gains on disposals in 'TaxYear 2024' on or after 30 October 2024 (post-Budget rate period).
gainsFromAutumnBudget2024 :: TaxYearSummary -> Rational
gainsFromAutumnBudget2024 TaxYearSummary {..} =
  sum
    [ g
    | md <- tysDisposals,
      mdDate md >= autumnBudget2024Cutoff,
      let g = disposalGainLoss md,
      g > 0
    ]

-- | Build a 'TaxYearSummary' from the disposals falling in that tax year and its closing S104 pool.
buildTaxYearSummary :: TaxYear -> [MatchedDisposal] -> S104Pool -> TaxYearSummary
buildTaxYearSummary tysTaxYear tysDisposals tysClosingPool =
  let tysDisposalCount = length tysDisposals
      tysGrossProceeds = sum (map mdGrossProceeds tysDisposals)
      tysAllowableCosts = sum (map disposalAllowableCost tysDisposals)
      gainsAndLosses = map disposalGainLoss tysDisposals
      tysTotalGains = sum [g | g <- gainsAndLosses, g > 0]
      tysTotalLosses = sum [negate g | g <- gainsAndLosses, g < 0]
      tysNetGain = tysTotalGains - tysTotalLosses
      tysAnnualExemptAmount = annualExemptAmount tysTaxYear
      tysTaxableGainSingleCommodity =
        fmap (\aea -> max 0 (tysNetGain - aea)) tysAnnualExemptAmount
      crossYearBnbQty =
        sum
          [ mpQty mp
          | md <- tysDisposals,
            mp <- mdMatches md,
            BedAndBreakfast acqDate <- [mpRule mp],
            acqDate > taxYearEnd tysTaxYear
          ]
      tysPhysicalClosingQty = poolQty tysClosingPool - crossYearBnbQty
   in TaxYearSummary {..}

-- | Full multi-year UK CGT calculation result for a single commodity.
data CgtReport = CgtReport
  { crTaxYears :: [TaxYearSummary],
    crCorporateActions :: [CorporateAction],
    crFinalPool :: S104Pool
  }
  deriving (Eq, Show)

-- | Closing Section 104 pool state for one commodity at the end of a tax year.
data CommodityYearPool = CommodityYearPool
  { cypCommodity :: Text,
    cypClosingPool :: S104Pool,
    cypPhysicalClosingQty :: Rational,
    cypActiveInYear :: Bool
  }
  deriving (Eq, Show)

-- | Aggregated UK CGT figures across one or more commodities for a single tax year.
data PortfolioTaxYearSummary = PortfolioTaxYearSummary
  { ptysTaxYear :: TaxYear,
    ptysDisposals :: [MatchedDisposal],
    ptysDisposalCount :: Int,
    ptysGrossProceeds :: Rational,
    ptysAllowableCosts :: Rational,
    ptysTotalGains :: Rational,
    ptysTotalLosses :: Rational,
    ptysNetGain :: Rational,
    ptysAnnualExemptAmount :: Maybe Rational,
    ptysTaxableGain :: Maybe Rational,
    ptysClosingPools :: [CommodityYearPool]
  }
  deriving (Eq, Show)

-- | Full multi-year UK CGT calculation result across a portfolio of commodities.
data PortfolioCgtReport = PortfolioCgtReport
  { pcrCommodities :: [Text],
    pcrTaxYears :: [PortfolioTaxYearSummary],
    pcrCorporateActions :: [CorporateAction],
    pcrFinalPools :: [(Text, S104Pool)]
  }
  deriving (Eq, Show)

-- | Gains across all portfolio disposals in 'TaxYear 2024' before 30 October 2024.
portfolioGainsBeforeAutumnBudget2024 :: PortfolioTaxYearSummary -> Rational
portfolioGainsBeforeAutumnBudget2024 PortfolioTaxYearSummary {..} =
  sum
    [ g
    | md <- ptysDisposals,
      mdDate md < autumnBudget2024Cutoff,
      let g = disposalGainLoss md,
      g > 0
    ]

-- | Gains across all portfolio disposals in 'TaxYear 2024' on or after 30 October 2024.
portfolioGainsFromAutumnBudget2024 :: PortfolioTaxYearSummary -> Rational
portfolioGainsFromAutumnBudget2024 PortfolioTaxYearSummary {..} =
  sum
    [ g
    | md <- ptysDisposals,
      mdDate md >= autumnBudget2024Cutoff,
      let g = disposalGainLoss md,
      g > 0
    ]

-- | Errors that prevent a valid UK CGT calculation.
data CalcError
  = InsufficientShares
      { errDate :: Day,
        errCommodity :: Text,
        errUnmatchedQty :: Rational,
        errPoolAvailable :: Rational
      }
  | InvalidRestructuring
      { errDate :: Day,
        errCommodity :: Text,
        errOldQty :: Rational,
        errNewQty :: Rational,
        errPoolQty :: Rational
      }
  | NonPositiveTradeQuantity
      { errDate :: Day,
        errCommodity :: Text,
        errQty :: Rational
      }
  deriving (Eq, Show)

-- | Render a human-readable error message for CLI output.
formatCalcError :: CalcError -> String
formatCalcError InsufficientShares {..} =
  printf
    "CGT calculation error on %s for %s: cannot match %.6f shares from Section 104 pool (only %.6f available). Check for missing earlier acquisition transactions."
    (show errDate)
    (T.unpack errCommodity)
    (fromRational errUnmatchedQty :: Double)
    (fromRational errPoolAvailable :: Double)
formatCalcError InvalidRestructuring {..} =
  printf
    "CGT calculation error on %s for %s: invalid restructuring (%f -> %f) with Section 104 pool quantity %f."
    (show errDate)
    (T.unpack errCommodity)
    (fromRational errOldQty :: Double)
    (fromRational errNewQty :: Double)
    (fromRational errPoolQty :: Double)
formatCalcError NonPositiveTradeQuantity {..} =
  printf
    "CGT calculation error on %s for %s: trade quantity must be positive, got %f."
    (show errDate)
    (T.unpack errCommodity)
    (fromRational errQty :: Double)

-- | Internal timeline event with exact 'Rational' quantities and costs.
data TimelineEvent
  = AcqEvent
      { aeDate :: Day,
        aeCommodity :: Text,
        aeRemQty :: Rational,
        aeRemCost :: Rational
      }
  | DispEvent
      { deDate :: Day,
        deCommodity :: Text,
        deTotalQty :: Rational,
        deUnmatchedQty :: Rational,
        deGrossProceeds :: Rational,
        deDisposalCosts :: Rational,
        dePriorMatches :: [MatchPiece]
      }
  | RestructEvent
      { reDate :: Day,
        reCommodity :: Text,
        reOldQty :: Rational,
        reNewQty :: Rational
      }
  deriving (Eq, Show)

eventDate :: TimelineEvent -> Day
eventDate AcqEvent {..} = aeDate
eventDate DispEvent {..} = deDate
eventDate RestructEvent {..} = reDate

isRestructEvent :: TimelineEvent -> Bool
isRestructEvent RestructEvent {} = True
isRestructEvent _ = False

-- | Pool same-day acquisitions and same-day disposals and match them under TCGA 1992 s.105(1).
-- Corporate restructuring events act as intra-day boundaries so pre- and post-split
-- share quantities are never mixed without scaling.
matchSameDay :: [TimelineEvent] -> [TimelineEvent]
matchSameDay =
  concatMap matchGroup . groupBy sameSession
  where
    sameSession a b =
      not (isRestructEvent a)
        && not (isRestructEvent b)
        && eventDate a == eventDate b

    matchGroup [] = []
    matchGroup [r@RestructEvent {}] = [r]
    matchGroup grp =
      case (aggregateAcqs grp, aggregateDisps grp) of
        (Nothing, Nothing) -> grp
        (Just acq, Nothing) -> [acq]
        (Nothing, Just disp) -> [disp]
        (Just acq@AcqEvent {..}, Just disp@DispEvent {..}) ->
          let matchedQty = min deUnmatchedQty aeRemQty
           in if matchedQty <= 0
                then [acq, disp]
                else
                  let (matchedCost, remAcqQty, remAcqCost)
                        | matchedQty == aeRemQty = (aeRemCost, 0, 0)
                        | otherwise =
                            let c = aeRemCost * (matchedQty / aeRemQty)
                             in (c, aeRemQty - matchedQty, aeRemCost - c)
                      piece = MatchPiece SameDay matchedQty matchedCost
                      disp' =
                        disp
                          { deUnmatchedQty = deUnmatchedQty - matchedQty,
                            dePriorMatches = dePriorMatches ++ [piece]
                          }
                   in if remAcqQty > 0
                        then
                          [ acq {aeRemQty = remAcqQty, aeRemCost = remAcqCost},
                            disp'
                          ]
                        else [disp']
        (Just a, Just d) -> [a, d]

    aggregateAcqs grp =
      case [e | e@AcqEvent {} <- grp] of
        [] -> Nothing
        first@AcqEvent {} : rest ->
          let allAcqs = first : rest
           in Just
                first
                  { aeRemQty = sum [aeRemQty | AcqEvent {..} <- allAcqs],
                    aeRemCost = sum [aeRemCost | AcqEvent {..} <- allAcqs]
                  }
        _ -> Nothing

    aggregateDisps grp =
      case [e | e@DispEvent {} <- grp] of
        [] -> Nothing
        first@DispEvent {} : rest ->
          let allDisps = first : rest
           in Just
                first
                  { deTotalQty = sum [deTotalQty | DispEvent {..} <- allDisps],
                    deUnmatchedQty = sum [deUnmatchedQty | DispEvent {..} <- allDisps],
                    deGrossProceeds = sum [deGrossProceeds | DispEvent {..} <- allDisps],
                    deDisposalCosts = sum [deDisposalCosts | DispEvent {..} <- allDisps],
                    dePriorMatches = concat [dePriorMatches | DispEvent {..} <- allDisps]
                  }
        _ -> Nothing

-- | Match remaining disposal quantities against acquisitions within the next 30 calendar days
-- in FIFO order under TCGA 1992 s.106A(5), normalizing across any intervening corporate
-- restructurings under s.106A(6).
matchBedAndBreakfast :: [TimelineEvent] -> [TimelineEvent]
matchBedAndBreakfast [] = []
matchBedAndBreakfast (ev : rest) =
  case ev of
    DispEvent {..}
      | deUnmatchedQty > 0 ->
          let cutoff = addDays 30 deDate
              (remUnmatched, bnbPieces, rest') =
                scanWindow deDate cutoff 1 deUnmatchedQty rest
              disp' =
                ev
                  { deUnmatchedQty = remUnmatched,
                    dePriorMatches = dePriorMatches ++ bnbPieces
                  }
           in disp' : matchBedAndBreakfast rest'
    _ -> ev : matchBedAndBreakfast rest
  where
    scanWindow ::
      Day ->
      Day ->
      Rational ->
      Rational ->
      [TimelineEvent] ->
      (Rational, [MatchPiece], [TimelineEvent])
    scanWindow _ _ _ remDisp [] = (remDisp, [], [])
    scanWindow dDisp cutoff cumFactor remDisp (e : es)
      | remDisp <= 0 || eventDate e > cutoff =
          (remDisp, [], e : es)
      | otherwise =
          case e of
            RestructEvent {..} ->
              let cumFactor' = cumFactor * (reNewQty / reOldQty)
                  (remDisp', pieces, es') =
                    scanWindow dDisp cutoff cumFactor' remDisp es
               in (remDisp', pieces, e : es')
            AcqEvent {..}
              | aeDate > dDisp && aeRemQty > 0 ->
                  let availDispUnits = aeRemQty / cumFactor
                   in if remDisp >= availDispUnits
                        then
                          let piece = MatchPiece (BedAndBreakfast aeDate) availDispUnits aeRemCost
                              acq' = e {aeRemQty = 0, aeRemCost = 0}
                              (remDisp', pieces, es') =
                                scanWindow dDisp cutoff cumFactor (remDisp - availDispUnits) es
                           in (remDisp', piece : pieces, acq' : es')
                        else
                          let matchedDispQty = remDisp
                              consumedAcqQty = matchedDispQty * cumFactor
                              matchedCost = aeRemCost * (consumedAcqQty / aeRemQty)
                              piece = MatchPiece (BedAndBreakfast aeDate) matchedDispQty matchedCost
                              acq' =
                                e
                                  { aeRemQty = aeRemQty - consumedAcqQty,
                                    aeRemCost = aeRemCost - matchedCost
                                  }
                           in (0, [piece], acq' : es)
            _ ->
              let (remDisp', pieces, es') =
                    scanWindow dDisp cutoff cumFactor remDisp es
               in (remDisp', pieces, e : es')

-- | Convert 'CgtRow's into validated 'TimelineEvent's in stable chronological order.
toTimelineEvents :: [CgtRow] -> Either CalcError [TimelineEvent]
toTimelineEvents rows = sortOn eventDate <$> traverse toEvent rows
  where
    toEvent TradeRow {..} =
      let qty = quantityToRational trQty
          gross = quantityToRational trGrossAmount
          incidental = quantityToRational trExpenses + quantityToRational trTax
       in if qty <= 0
            then Left (NonPositiveTradeQuantity trDate trCommodity qty)
            else case trType of
              Buy ->
                Right
                  AcqEvent
                    { aeDate = trDate,
                      aeCommodity = trCommodity,
                      aeRemQty = qty,
                      aeRemCost = gross + incidental
                    }
              Sell ->
                Right
                  DispEvent
                    { deDate = trDate,
                      deCommodity = trCommodity,
                      deTotalQty = qty,
                      deUnmatchedQty = qty,
                      deGrossProceeds = gross,
                      deDisposalCosts = incidental,
                      dePriorMatches = []
                    }
    toEvent RestructuringRow {..} =
      let oldQty = quantityToRational rrOldQty
          newQty = quantityToRational rrNewQty
       in if oldQty <= 0 || newQty <= 0
            then
              Left
                InvalidRestructuring
                  { errDate = rrDate,
                    errCommodity = rrCommodity,
                    errOldQty = oldQty,
                    errNewQty = newQty,
                    errPoolQty = 0
                  }
            else
              Right
                RestructEvent
                  { reDate = rrDate,
                    reCommodity = rrCommodity,
                    reOldQty = oldQty,
                    reNewQty = newQty
                  }

-- | Walk the timeline chronologically to apply Section 104 pooling and restructurings.
walkS104 ::
  [TimelineEvent] ->
  Either CalcError ([(Day, S104Pool)], [MatchedDisposal], [CorporateAction], S104Pool)
walkS104 events = do
  (revHistory, revDisposals, revActions, finalPool) <-
    foldl' step (Right ([], [], [], emptyPool)) events
  Right (reverse revHistory, reverse revDisposals, reverse revActions, finalPool)
  where
    step acc ev = do
      (history, disposals, actions, pool@S104Pool {..}) <- acc
      case ev of
        AcqEvent {..}
          | aeRemQty <= 0 -> Right (history, disposals, actions, pool)
          | otherwise ->
              let pool' = S104Pool (poolQty + aeRemQty) (poolCost + aeRemCost)
               in Right ((aeDate, pool') : history, disposals, actions, pool')
        RestructEvent {..}
          | reOldQty <= 0 || reNewQty <= 0 || poolQty <= 0 ->
              Left
                InvalidRestructuring
                  { errDate = reDate,
                    errCommodity = reCommodity,
                    errOldQty = reOldQty,
                    errNewQty = reNewQty,
                    errPoolQty = poolQty
                  }
          | otherwise ->
              let factor = reNewQty / reOldQty
                  newPoolQty = poolQty * factor
                  pool' = S104Pool newPoolQty poolCost
                  action =
                    CorporateAction
                      { caDate = reDate,
                        caCommodity = reCommodity,
                        caOldRatio = reOldQty,
                        caNewRatio = reNewQty,
                        caOldPoolQty = poolQty,
                        caNewPoolQty = newPoolQty,
                        caPoolCost = poolCost
                      }
               in Right ((reDate, pool') : history, disposals, action : actions, pool')
        DispEvent {..}
          | deUnmatchedQty <= 0 ->
              let md =
                    MatchedDisposal
                      { mdDate = deDate,
                        mdCommodity = deCommodity,
                        mdQty = deTotalQty,
                        mdGrossProceeds = deGrossProceeds,
                        mdDisposalCosts = deDisposalCosts,
                        mdMatches = dePriorMatches,
                        mdPoolAfter = pool
                      }
               in Right ((deDate, pool) : history, md : disposals, actions, pool)
          | deUnmatchedQty > poolQty ->
              Left
                InsufficientShares
                  { errDate = deDate,
                    errCommodity = deCommodity,
                    errUnmatchedQty = deUnmatchedQty,
                    errPoolAvailable = poolQty
                  }
          | otherwise ->
              let (allocatedCost, pool')
                    | deUnmatchedQty == poolQty = (poolCost, emptyPool)
                    | otherwise =
                        let c = poolCost * (deUnmatchedQty / poolQty)
                         in (c, S104Pool (poolQty - deUnmatchedQty) (poolCost - c))
                  s104Piece = MatchPiece Section104 deUnmatchedQty allocatedCost
                  md =
                    MatchedDisposal
                      { mdDate = deDate,
                        mdCommodity = deCommodity,
                        mdQty = deTotalQty,
                        mdGrossProceeds = deGrossProceeds,
                        mdDisposalCosts = deDisposalCosts,
                        mdMatches = dePriorMatches ++ [s104Piece],
                        mdPoolAfter = pool'
                      }
               in Right ((deDate, pool') : history, md : disposals, actions, pool')

-- | Look up the Section 104 pool state as of the end of the given date.
poolAtOrBefore :: Day -> [(Day, S104Pool)] -> S104Pool
poolAtOrBefore cutoff history =
  case [p | (d, p) <- history, d <= cutoff] of
    [] -> emptyPool
    ps -> last ps

-- | Compute the physical share balance held as of the end of the given date.
physicalQtyAtOrBefore :: Day -> [TimelineEvent] -> Rational
physicalQtyAtOrBefore cutoff =
  foldl' step 0 . filter (\e -> eventDate e <= cutoff)
  where
    step q AcqEvent {..} = q + aeRemQty
    step q DispEvent {..} = q - deTotalQty
    step q RestructEvent {..} = q * (reNewQty / reOldQty)

rowCommodity :: CgtRow -> Text
rowCommodity TradeRow {..} = trCommodity
rowCommodity RestructuringRow {..} = rrCommodity

-- | Calculate UK CGT across all tax years from a list of 'CgtRow's for a single commodity.
calculateCgt :: [CgtRow] -> Either CalcError CgtReport
calculateCgt rows = do
  rawEvents <- toTimelineEvents rows
  let events = matchBedAndBreakfast (matchSameDay rawEvents)
  (poolHistory, disposals, corporateActions, finalPool) <- walkS104 events
  let grouped =
        groupBy
          (\a b -> taxYearOf (mdDate a) == taxYearOf (mdDate b))
          disposals
      summaries =
        [ (buildTaxYearSummary ty ds (poolAtOrBefore endDay poolHistory))
            { tysPhysicalClosingQty = physicalQtyAtOrBefore endDay rawEvents
            }
        | ds@(d : _) <- grouped,
          let ty = taxYearOf (mdDate d),
          let endDay = taxYearEnd ty
        ]
  Right
    CgtReport
      { crTaxYears = summaries,
        crCorporateActions = corporateActions,
        crFinalPool = finalPool
      }

-- | Calculate UK CGT across all tax years for a portfolio of commodities, running
-- same-day, 30-day B&B, and Section 104 pooling independently per commodity and
-- aggregating chargeable gains, allowable losses, and the Annual Exempt Amount per tax year.
calculatePortfolioCgt :: [Text] -> [CgtRow] -> Either CalcError PortfolioCgtReport
calculatePortfolioCgt requestedComms rows = do
  let cleanRequested = nub [c | c <- requestedComms, not (T.null c)]
      comms
        | not (null cleanRequested) = cleanRequested
        | otherwise = nub (map rowCommodity rows)
      rowsByComm =
        foldr
          (\r m -> Map.insertWith (++) (rowCommodity r) [r] m)
          Map.empty
          rows
      calcOne comm = do
        rawEvents <- toTimelineEvents (Map.findWithDefault [] comm rowsByComm)
        let events = matchBedAndBreakfast (matchSameDay rawEvents)
        (poolHistory, disposals, corporateActions, finalPool) <- walkS104 events
        Right (comm, rawEvents, poolHistory, disposals, corporateActions, finalPool)
  perComm <- traverse calcOne comms
  let disposalYears =
        Set.toAscList $
          Set.fromList
            [ taxYearOf (mdDate d)
            | (_, _, _, ds, _, _) <- perComm,
              d <- ds
            ]
      buildYear ty =
        let endDay = taxYearEnd ty
            ptysTaxYear = ty
            ptysDisposals =
              sortOn
                (\d -> (mdDate d, mdCommodity d))
                [ d
                | (_, _, _, ds, _, _) <- perComm,
                  d <- ds,
                  taxYearOf (mdDate d) == ty
                ]
            ptysDisposalCount = length ptysDisposals
            ptysGrossProceeds = sum (map mdGrossProceeds ptysDisposals)
            ptysAllowableCosts = sum (map disposalAllowableCost ptysDisposals)
            gls = map disposalGainLoss ptysDisposals
            ptysTotalGains = sum [g | g <- gls, g > 0]
            ptysTotalLosses = sum [negate g | g <- gls, g < 0]
            ptysNetGain = ptysTotalGains - ptysTotalLosses
            ptysAnnualExemptAmount = annualExemptAmount ty
            ptysTaxableGain =
              fmap (\aea -> max 0 (ptysNetGain - aea)) ptysAnnualExemptAmount
            ptysClosingPools =
              [ CommodityYearPool
                  { cypCommodity = comm,
                    cypClosingPool = poolAtOrBefore endDay poolHistory,
                    cypPhysicalClosingQty = physicalQtyAtOrBefore endDay rawEvents,
                    cypActiveInYear = any (\e -> taxYearOf (eventDate e) == ty) rawEvents
                  }
              | (comm, rawEvents, poolHistory, _, _, _) <- perComm
              ]
         in PortfolioTaxYearSummary {..}
      allCorporateActions =
        sortOn
          (\ca -> (caDate ca, caCommodity ca))
          (concat [cas | (_, _, _, _, cas, _) <- perComm])
      finalPools = [(comm, finalPool) | (comm, _, _, _, _, finalPool) <- perComm]
  Right
    PortfolioCgtReport
      { pcrCommodities = comms,
        pcrTaxYears = map buildYear disposalYears,
        pcrCorporateActions = allCorporateActions,
        pcrFinalPools = finalPools
      }

-- | Convert a hledger 'Quantity' ('Data.Decimal.Decimal') losslessly to an exact 'Rational'.
quantityToRational :: Quantity -> Rational
quantityToRational = toRational

-- | Round an exact 'Rational' currency amount to 2 decimal places (half-to-even).
roundToPence :: Rational -> Quantity
roundToPence = roundTo 2 . fromRational

-- | Format an exact 'Rational' currency amount rounded to pence with thousands separators.
formatMoney :: Text -> Rational -> Text
formatMoney targetCurrency amount =
  let rounded = roundToPence amount
      sign = if rounded < 0 then "-" else ""
      currPrefix
        | not (T.null targetCurrency) && T.all isAlpha targetCurrency = targetCurrency <> " "
        | otherwise = targetCurrency
      (intPart, fracPart) = break (== '.') (show (abs rounded))
   in sign <> currPrefix <> T.pack (insertCommas intPart ++ fracPart)
  where
    insertCommas :: String -> String
    insertCommas = reverse . intercalate "," . chunksOf3 . reverse

    chunksOf3 :: [a] -> [[a]]
    chunksOf3 [] = []
    chunksOf3 xs =
      let (h, t) = splitAt 3 xs
       in h : chunksOf3 t

-- | Format an exact 'Rational' share quantity (up to 8 decimal places, trimming trailing zeros).
formatShareQty :: Rational -> Text
formatShareQty qty =
  let rounded = roundTo 8 (fromRational qty :: Quantity)
   in T.dropWhileEnd (== '.') . T.dropWhileEnd (== '0') $ T.pack (show rounded)

formatUnitRate :: Text -> Rational -> Rational -> Text
formatUnitRate targetCurrency totalAmount qty
  | qty <= 0 = ""
  | otherwise = " [@ " <> formatMoney targetCurrency (totalAmount / qty) <> "/share]"

formatPool :: Text -> Text -> S104Pool -> Text
formatPool commodity targetCurrency S104Pool {..} =
  formatShareQty poolQty
    <> " "
    <> commodity
    <> " (cost "
    <> formatMoney targetCurrency poolCost
    <> ")"
    <> formatUnitRate targetCurrency poolCost poolQty

formatCorporateAction :: Text -> CorporateAction -> Text
formatCorporateAction targetCurrency CorporateAction {..} =
  let ratio = caNewRatio / caOldRatio
      n = numerator ratio
      d = denominator ratio
      kindLabel
        | ratio > 1 = "split"
        | ratio < 1 = "consolidation"
        | otherwise = "restructuring"
   in "  - "
        <> T.pack (show caDate)
        <> ": "
        <> T.pack (show n)
        <> ":"
        <> T.pack (show d)
        <> " "
        <> kindLabel
        <> " (S104 pool: "
        <> formatShareQty caOldPoolQty
        <> " -> "
        <> formatShareQty caNewPoolQty
        <> " "
        <> caCommodity
        <> ", cost "
        <> formatMoney targetCurrency caPoolCost
        <> " unchanged)"

formatMatchRule :: MatchRule -> Text
formatMatchRule SameDay = "Same-day (s.105)"
formatMatchRule (BedAndBreakfast acqDate) = "30-day B&B (" <> T.pack (show acqDate) <> ")"
formatMatchRule Section104 = "Section 104 pool"

isSterling :: Text -> Bool
isSterling curr = curr == "£" || T.toUpper curr == "GBP"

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
      mkRow PortfolioTaxYearSummary {..} =
        let taxableCell
              | not (isSterling targetCurrency) = "n/a"
              | otherwise =
                  maybe "unknown" (formatMoney targetCurrency) ptysTaxableGain
         in [ formatTaxYear ptysTaxYear,
              T.pack (show ptysDisposalCount),
              formatMoney targetCurrency ptysGrossProceeds,
              formatMoney targetCurrency ptysAllowableCosts,
              formatMoney targetCurrency ptysTotalGains,
              formatMoney targetCurrency ptysTotalLosses,
              formatMoney targetCurrency ptysNetGain,
              taxableCell
            ]
      rows = map mkRow summaries
      allRows = headers : rows
      colWidths = map (foldl' max 0 . map T.length) (transpose allRows)
      padCell isRight w txt =
        let pad = T.replicate (max 0 (w - T.length txt)) " "
         in if isRight then pad <> txt else txt <> pad
      formatRow cells =
        "  " <> T.intercalate "   " (zipWith3 padCell aligns colWidths cells)
      sepRow =
        "  " <> T.intercalate "   " [T.replicate w "-" | w <- colWidths]
   in ["Overview Across Tax Years:", formatRow headers, sepRow]
        ++ map formatRow rows
        ++ [""]

renderDisposal :: Text -> (Int, MatchedDisposal) -> [Text]
renderDisposal targetCurrency (idx, md@MatchedDisposal {..}) =
  let dispCostsSuffix
        | roundToPence mdDisposalCosts == 0 = ""
        | otherwise = " (disposal costs: " <> formatMoney targetCurrency mdDisposalCosts <> ")"
      headerLine =
        "  "
          <> T.pack (show idx)
          <> ". "
          <> T.pack (show mdDate)
          <> ": Sold "
          <> formatShareQty mdQty
          <> " "
          <> mdCommodity
          <> " for "
          <> formatMoney targetCurrency mdGrossProceeds
          <> dispCostsSuffix
          <> formatUnitRate targetCurrency mdGrossProceeds mdQty
      matchLines =
        [ "       - "
            <> formatMatchRule mpRule
            <> ": "
            <> formatShareQty mpQty
            <> " "
            <> mdCommodity
            <> " (cost "
            <> formatMoney targetCurrency mpAcquisitionCost
            <> ")"
            <> formatUnitRate targetCurrency mpAcquisitionCost mpQty
        | MatchPiece {..} <- mdMatches
        ]
      gl = disposalGainLoss md
      glText
        | roundToPence gl < 0 = "Loss: " <> formatMoney targetCurrency (negate gl)
        | otherwise = "Gain: " <> formatMoney targetCurrency gl
      costGainLine =
        "     Allowable cost: "
          <> formatMoney targetCurrency (disposalAllowableCost md)
          <> " | "
          <> glText
      poolAfterLine =
        "     S104 pool after: " <> formatPool mdCommodity targetCurrency mdPoolAfter
   in [headerLine, "     Matched:"] ++ matchLines ++ [costGainLine, poolAfterLine]

hasPortfolioPennyRoundingDrift :: PortfolioTaxYearSummary -> Bool
hasPortfolioPennyRoundingDrift PortfolioTaxYearSummary {..} =
  let gls = map disposalGainLoss ptysDisposals
      rProceeds = sum [roundToPence (mdGrossProceeds md) | md <- ptysDisposals]
      rCosts = sum [roundToPence (disposalAllowableCost md) | md <- ptysDisposals]
      rGains = sum [roundToPence g | g <- gls, roundToPence g > 0]
      rLosses = sum [roundToPence (negate g) | g <- gls, roundToPence g < 0]
   in rProceeds /= roundToPence ptysGrossProceeds
        || rCosts /= roundToPence ptysAllowableCosts
        || rGains /= roundToPence ptysTotalGains
        || rLosses /= roundToPence ptysTotalLosses

formatCrossYearBnbNote :: Text -> TaxYear -> CommodityYearPool -> [Text]
formatCrossYearBnbNote indent ty CommodityYearPool {..}
  | cypPhysicalClosingQty /= poolQty cypClosingPool =
      let diff = abs (poolQty cypClosingPool - cypPhysicalClosingQty)
          endDayText = T.pack (show (taxYearEnd ty))
       in [ indent
              <> "(held on "
              <> endDayText
              <> ": "
              <> formatShareQty cypPhysicalClosingQty
              <> " "
              <> cypCommodity
              <> "; "
              <> formatShareQty diff
              <> " "
              <> cypCommodity
              <> " matched via B&B after 5 April)"
          ]
  | otherwise = []

renderPortfolioTaxYear :: Text -> [CorporateAction] -> PortfolioTaxYearSummary -> [Text]
renderPortfolioTaxYear targetCurrency allActions ptys@PortfolioTaxYearSummary {..} =
  let yearHeader =
        "=== Tax Year "
          <> formatTaxYear ptysTaxYear
          <> " ("
          <> T.pack (show (taxYearStart ptysTaxYear))
          <> " to "
          <> T.pack (show (taxYearEnd ptysTaxYear))
          <> ") ==="
      (aeaText, taxableText, footnoteLines)
        | not (isSterling targetCurrency) =
            ( "n/a (target currency is not GBP/£)",
              "n/a (target currency is not GBP/£)",
              []
            )
        | otherwise =
            case (ptysAnnualExemptAmount, ptysTaxableGain) of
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
      budgetSplitLines
        | ptysTaxYear == TaxYear 2024 && ptysTotalGains > 0 =
            [ "    to 29 Oct 2024:     "
                <> formatMoney targetCurrency (portfolioGainsBeforeAutumnBudget2024 ptys)
                <> " (pre-Budget rate period)",
              "    from 30 Oct 2024:   "
                <> formatMoney targetCurrency (portfolioGainsFromAutumnBudget2024 ptys)
                <> " (post-Budget rate period)"
            ]
        | otherwise = []
      closingPoolsLines =
        case ptysClosingPools of
          [cyp@CommodityYearPool {..}] ->
            ("  Closing S104 pool:    " <> formatPool cypCommodity targetCurrency cypClosingPool)
              : formatCrossYearBnbNote "                        " ptysTaxYear cyp
          manyPools ->
            let relevantPools =
                  [ cyp
                  | cyp <- manyPools,
                    poolQty (cypClosingPool cyp) > 0
                      || cypPhysicalClosingQty cyp /= 0
                      || cypActiveInYear cyp
                  ]
                shown = if null relevantPools then manyPools else relevantPools
                renderOnePool cyp@CommodityYearPool {..} =
                  ("    - " <> formatPool cypCommodity targetCurrency cypClosingPool)
                    : formatCrossYearBnbNote "      " ptysTaxYear cyp
             in "  Closing S104 pools:" : concatMap renderOnePool shown
      lossNoteLines
        | roundToPence ptysNetGain < 0 =
            [ "  (Net loss of "
                <> formatMoney targetCurrency (negate ptysNetGain)
                <> " available to claim/carry forward; prior-year losses are not deducted above)"
            ]
        | otherwise = []
      roundingNoteLines
        | hasPortfolioPennyRoundingDrift ptys =
            ["  (Note: year totals sum exact unrounded figures before rounding to pence)"]
        | otherwise = []
      summaryLines =
        [ yearHeader,
          "Summary:",
          "  Disposals:            " <> T.pack (show ptysDisposalCount),
          "  Disposal proceeds:    " <> formatMoney targetCurrency ptysGrossProceeds,
          "  Allowable costs:      " <> formatMoney targetCurrency ptysAllowableCosts,
          "  Total gains:          " <> formatMoney targetCurrency ptysTotalGains
        ]
          ++ budgetSplitLines
          ++ [ "  Total losses:         " <> formatMoney targetCurrency ptysTotalLosses,
               "  Net gain/loss:        " <> formatMoney targetCurrency ptysNetGain,
               "  Annual Exempt Amount: " <> aeaText,
               "  Taxable gain*:        " <> taxableText
             ]
          ++ closingPoolsLines
          ++ footnoteLines
          ++ lossNoteLines
          ++ roundingNoteLines
      yearActions = [ca | ca <- allActions, taxYearOf (caDate ca) == ptysTaxYear]
      corporateActionSection
        | null yearActions = []
        | otherwise =
            ["", "Corporate actions:"]
              ++ map (formatCorporateAction targetCurrency) yearActions
      disposalBlocks =
        concatMap (renderDisposal targetCurrency) (zip [1 ..] ptysDisposals)
   in summaryLines
        ++ corporateActionSection
        ++ ["", "Disposals:"]
        ++ disposalBlocks
        ++ [""]

-- | Render a plain-text UK CGT report across a portfolio of one or more commodities.
renderPortfolioTextReport :: [Text] -> Text -> [CgtRow] -> Either String [Text]
renderPortfolioTextReport requestedComms targetCurrency rows =
  case calculatePortfolioCgt requestedComms rows of
    Left err -> Left (formatCalcError err)
    Right PortfolioCgtReport {..}
      | null pcrCommodities ->
          let title = "UK Capital Gains Tax Report"
              underline = T.replicate (T.length title) "="
           in Right
                [ title,
                  underline,
                  "",
                  "No non-currency commodities found in matched accounts."
                ]
      | otherwise ->
          let title = "UK Capital Gains Tax Report: " <> T.intercalate ", " pcrCommodities
              underline = T.replicate (T.length title) "="
              overviewSection
                | length pcrTaxYears > 1 = renderPortfolioOverviewTable targetCurrency pcrTaxYears
                | otherwise = []
              disposalYears = map ptysTaxYear pcrTaxYears
              orphanActions =
                [ ca
                | ca <- pcrCorporateActions,
                  taxYearOf (caDate ca) `notElem` disposalYears
                ]
              orphanActionsSection
                | null orphanActions = []
                | otherwise =
                    ["Corporate actions (in tax years without disposals):"]
                      ++ map (formatCorporateAction targetCurrency) orphanActions
                      ++ [""]
              body
                | null pcrTaxYears = ["No disposals recorded.", ""] ++ orphanActionsSection
                | otherwise =
                    overviewSection
                      ++ concatMap (renderPortfolioTaxYear targetCurrency pcrCorporateActions) pcrTaxYears
                      ++ orphanActionsSection
              footerLines =
                case pcrFinalPools of
                  [(comm, pool)] ->
                    ["Final Section 104 pool: " <> formatPool comm targetCurrency pool]
                  manyPools ->
                    "Final Section 104 pools:"
                      : [ "  - " <> formatPool comm targetCurrency pool
                        | (comm, pool) <- manyPools
                        ]
           in Right ([title, underline, ""] ++ body ++ footerLines)

-- | Render a plain-text UK CGT report for a single commodity from chronological 'CgtRow's.
renderTextReport :: Text -> Text -> [CgtRow] -> Either String [Text]
renderTextReport commodity =
  renderPortfolioTextReport [commodity]
