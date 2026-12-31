-- | Domain types, precision helpers, and summary constructors for UK Capital Gains Tax calculations.
module Hledger.Ukcgt.Calc.Types
  ( -- * Section 104 Pool & Corporate Actions
    S104Pool (..),
    emptyPool,
    MarketValuation (..),
    RestructuringDetails (..),
    SpinOffDetails (..),
    CorporateAction (..),
    corporateActionDate,
    corporateActionCommodities,
    EriDetails (..),

    -- * Disposal Matching
    MatchRule (..),
    MatchPiece (..),
    MatchedDisposal (..),
    disposalAcquisitionCost,
    disposalAllowableCost,
    disposalGainLoss,
    disposalGainsWhere,
    disposalLossesWhere,

    -- * Tax Year & Report Summaries
    DisposalYearTotals (..),
    summarizeDisposals,
    TaxYearSummary (..),
    buildTaxYearSummary,
    gainsBeforeAutumnBudget2024,
    gainsFromAutumnBudget2024,
    lossesBeforeAutumnBudget2024,
    lossesFromAutumnBudget2024,
    CgtReport (..),
    CommodityYearPool (..),
    PortfolioTaxYearSummary (..),
    PortfolioCgtReport (..),
    portfolioGainsBeforeAutumnBudget2024,
    portfolioGainsFromAutumnBudget2024,
    portfolioLossesBeforeAutumnBudget2024,
    portfolioLossesFromAutumnBudget2024,

    -- * Errors
    CalcError (..),
    formatCalcError,

    -- * Precision & Formatting Helpers
    quantityToRational,
    roundToPence,
    formatMoney,
    formatShareQty,
  )
where

import Data.Char (isAlpha)
import Data.Decimal (roundTo)
import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Hledger.Data.Types (Quantity)
import Hledger.Ukcgt.TaxYear
  ( TaxYear,
    annualExemptAmount,
    autumnBudget2024Cutoff,
    taxYearEnd,
  )
import Text.Printf (printf)

-- | Exact state of a Section 104 holding at a point in time.
data S104Pool = S104Pool
  { qty :: Rational,
    cost :: Rational
  }
  deriving (Eq, Show)

-- | Empty Section 104 pool (@0@ shares, @0@ cost).
emptyPool :: S104Pool
emptyPool = S104Pool {qty = 0, cost = 0}

-- | Latest known market price (in target currency) for a commodity from journal @P@ directives.
data MarketValuation = MarketValuation
  { priceDate :: Day,
    unitPrice :: Rational
  }
  deriving (Eq, Show)

-- | Share split or consolidation applied to a Section 104 pool (TCGA 1992 s.127).
data RestructuringDetails = RestructuringDetails
  { date :: Day,
    commodity :: Text,
    -- | Share ratio denominator (pre-restructuring units).
    oldQty :: Rational,
    -- | Share ratio numerator (post-restructuring units).
    newQty :: Rational,
    -- | Section 104 pool quantity immediately before the split or consolidation.
    oldPoolQty :: Rational,
    -- | Section 104 pool quantity immediately after the split or consolidation.
    newPoolQty :: Rational,
    -- | Unchanged Section 104 pool cost across the split or consolidation.
    poolCost :: Rational
  }
  deriving (Eq, Show)

-- | Corporate spin-off / demerger cost-basis apportionment applied across parent and child pools
-- (TCGA 1992 s.127, s.129–s.130).
data SpinOffDetails = SpinOffDetails
  { -- | Effective date of the corporate spin-off / demerger.
    date :: Day,
    -- | Child security received (e.g. @\"GEHC\"@).
    commodity :: Text,
    -- | Parent security from which cost was apportioned (e.g. @\"GE\"@).
    parentCommodity :: Text,
    -- | Quantity of child shares received.
    qty :: Rational,
    -- | Parent Section 104 pool quantity on 'date'.
    parentQty :: Rational,
    -- | Parent Section 104 pool cost immediately before the spin-off.
    parentOldCost :: Rational,
    -- | Parent Section 104 pool cost remaining after the spin-off.
    parentNewCost :: Rational,
    -- | Cost apportioned from the parent pool to this child pool.
    apportionedCost :: Rational,
    -- | Child Section 104 pool immediately after the spin-off (including any incidental expenses).
    childPoolAfter :: S104Pool
  }
  deriving (Eq, Show)

-- | Corporate action applied to one or more Section 104 pools.
data CorporateAction
  = RestructuringAction RestructuringDetails
  | SpinOffAction SpinOffDetails
  deriving (Eq, Show)

-- | Effective date of a 'CorporateAction'.
corporateActionDate :: CorporateAction -> Day
corporateActionDate (RestructuringAction r) = r.date
corporateActionDate (SpinOffAction s) = s.date

-- | Commodities whose Section 104 pools were affected by a 'CorporateAction'.
corporateActionCommodities :: CorporateAction -> [Text]
corporateActionCommodities (RestructuringAction r) = [r.commodity]
corporateActionCommodities (SpinOffAction s) = [s.commodity, s.parentCommodity]

-- | Excess Reported Income (ERI) applied to a Section 104 pool for an offshore
-- reporting fund (Offshore Funds (Tax) Regulations 2009, regs 94 & 99).
data EriDetails = EriDetails
  { -- | End date of the fund's accounting / reporting period.
    reportingPeriodEnd :: Day,
    -- | Statutory fund distribution date (6 calendar months after 'reportingPeriodEnd';
    -- determines the UK tax year in which the notional income is reportable).
    distributionDate :: Day,
    -- | Commodity symbol in the journal (e.g. @\"VANGMSI\"@ or @\"WLDS\"@).
    commodity :: Text,
    -- | Fund ISIN (e.g. @\"IE00B3X1LS57\"@).
    isin :: Text,
    -- | Units held in the Section 104 pool at the end of 'reportingPeriodEnd'.
    unitsHeld :: Rational,
    -- | Excess reported income per unit in 'originalCurrency'.
    eriPerUnitOriginal :: Rational,
    -- | ISO 4217 currency code of 'eriPerUnitOriginal' (e.g. @\"GBP\"@ or @\"USD\"@).
    originalCurrency :: Text,
    -- | Excess reported income per unit converted to the target currency.
    eriPerUnitTarget :: Rational,
    -- | Total ERI added to Section 104 allowable cost (@unitsHeld * eriPerUnitTarget@).
    totalEri :: Rational,
    -- | Section 104 pool cost immediately before applying this ERI uplift.
    poolCostBefore :: Rational,
    -- | Section 104 pool cost immediately after applying this ERI uplift.
    poolCostAfter :: Rational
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
  { rule :: MatchRule,
    -- | Quantity matched (in disposal-date share units).
    qty :: Rational,
    -- | Apportioned allowable acquisition cost (including acquisition fees and stamp duty).
    acquisitionCost :: Rational
  }
  deriving (Eq, Show)

-- | A same-day aggregated disposal together with its matched acquisition pieces.
data MatchedDisposal = MatchedDisposal
  { date :: Day,
    commodity :: Text,
    qty :: Rational,
    -- | Gross disposal proceeds before deducting incidental disposal costs.
    grossProceeds :: Rational,
    -- | Incidental costs of disposal (selling fees and taxes).
    disposalCosts :: Rational,
    -- | Breakdown of how 'qty' was matched across 'SameDay', 'BedAndBreakfast', and 'Section104'.
    matches :: [MatchPiece],
    -- | Section 104 pool immediately after processing this disposal on 'date'.
    poolAfter :: S104Pool
  }
  deriving (Eq, Show)

-- | Total allowable acquisition cost across all matched pieces of a disposal.
disposalAcquisitionCost :: MatchedDisposal -> Rational
disposalAcquisitionCost disp = sum [piece.acquisitionCost | piece <- disp.matches]

-- | Total allowable cost of a disposal (acquisition cost plus incidental disposal costs),
-- matching HMRC SA108 reporting.
disposalAllowableCost :: MatchedDisposal -> Rational
disposalAllowableCost disp = disposalAcquisitionCost disp + disp.disposalCosts

-- | Chargeable gain (positive) or allowable loss (negative) on a disposal.
disposalGainLoss :: MatchedDisposal -> Rational
disposalGainLoss disp = disp.grossProceeds - disposalAllowableCost disp

-- | Sum positive gains across disposals whose date satisfies a predicate.
disposalGainsWhere :: (Day -> Bool) -> [MatchedDisposal] -> Rational
disposalGainsWhere datePred disposals =
  sum
    [ g
    | disp <- disposals,
      datePred disp.date,
      let g = disposalGainLoss disp,
      g > 0
    ]

-- | Sum allowable losses (as a non-negative magnitude) across disposals whose date satisfies a predicate.
disposalLossesWhere :: (Day -> Bool) -> [MatchedDisposal] -> Rational
disposalLossesWhere datePred disposals =
  sum
    [ negate g
    | disp <- disposals,
      datePred disp.date,
      let g = disposalGainLoss disp,
      g < 0
    ]

-- | Shared tax-year disposal totals used by both single-commodity and portfolio summaries.
data DisposalYearTotals = DisposalYearTotals
  { disposalCount :: Int,
    grossProceeds :: Rational,
    allowableCosts :: Rational,
    totalGains :: Rational,
    totalLosses :: Rational,
    netGain :: Rational,
    annualExemptAmount :: Maybe Rational,
    taxableGain :: Maybe Rational
  }
  deriving (Eq, Show)

-- | Aggregate proceeds, allowable costs, gains, losses, net gain, and AEA deduction
-- across all disposals falling in a given 'TaxYear'.
summarizeDisposals :: TaxYear -> [MatchedDisposal] -> DisposalYearTotals
summarizeDisposals ty disposals =
  let count = length disposals
      proceeds = sum [d.grossProceeds | d <- disposals]
      costs = sum [disposalAllowableCost d | d <- disposals]
      gainsAndLosses = map disposalGainLoss disposals
      gains = sum [g | g <- gainsAndLosses, g > 0]
      losses = sum [negate g | g <- gainsAndLosses, g < 0]
      net = gains - losses
      aea = Hledger.Ukcgt.TaxYear.annualExemptAmount ty
      taxable = fmap (\allowance -> max 0 (net - allowance)) aea
   in DisposalYearTotals
        { disposalCount = count,
          grossProceeds = proceeds,
          allowableCosts = costs,
          totalGains = gains,
          totalLosses = losses,
          netGain = net,
          annualExemptAmount = aea,
          taxableGain = taxable
        }

-- | Aggregated UK CGT figures for a single commodity in a single tax year.
data TaxYearSummary = TaxYearSummary
  { taxYear :: TaxYear,
    disposals :: [MatchedDisposal],
    disposalCount :: Int,
    grossProceeds :: Rational,
    allowableCosts :: Rational,
    -- | Total gains from disposals in the year that produced a gain (before deducting losses).
    totalGains :: Rational,
    -- | Total losses (as a non-negative number) from disposals in the year that produced a loss.
    totalLosses :: Rational,
    -- | Net gain or loss for the year (@totalGains - totalLosses@).
    netGain :: Rational,
    -- | Statutory Annual Exempt Amount (if known for this tax year).
    annualExemptAmount :: Maybe Rational,
    -- | Net gain after deducting the Annual Exempt Amount (floored at 0),
    -- assuming no other commodities or brought-forward losses.
    taxableGainSingleCommodity :: Maybe Rational,
    -- | Section 104 pool at the end of the tax year (5 April).
    closingPool :: S104Pool,
    -- | Physical share balance held at the end of the tax year (5 April).
    -- Differs from @closingPool.qty@ when a late-year disposal matches forward
    -- via 30-day Bed & Breakfast against an acquisition after 5 April.
    physicalClosingQty :: Rational
  }
  deriving (Eq, Show)

-- | Gains on disposals in 'TaxYear' @2024@ before 30 October 2024 (pre-Budget rate period).
gainsBeforeAutumnBudget2024 :: TaxYearSummary -> Rational
gainsBeforeAutumnBudget2024 tys =
  disposalGainsWhere (< autumnBudget2024Cutoff) tys.disposals

-- | Gains on disposals in 'TaxYear' @2024@ on or after 30 October 2024 (post-Budget rate period).
gainsFromAutumnBudget2024 :: TaxYearSummary -> Rational
gainsFromAutumnBudget2024 tys =
  disposalGainsWhere (>= autumnBudget2024Cutoff) tys.disposals

-- | Losses (non-negative) on disposals in 'TaxYear' @2024@ before 30 October 2024 (pre-Budget rate period).
lossesBeforeAutumnBudget2024 :: TaxYearSummary -> Rational
lossesBeforeAutumnBudget2024 tys =
  disposalLossesWhere (< autumnBudget2024Cutoff) tys.disposals

-- | Losses (non-negative) on disposals in 'TaxYear' @2024@ on or after 30 October 2024 (post-Budget rate period).
lossesFromAutumnBudget2024 :: TaxYearSummary -> Rational
lossesFromAutumnBudget2024 tys =
  disposalLossesWhere (>= autumnBudget2024Cutoff) tys.disposals

-- | Build a 'TaxYearSummary' from the disposals falling in that tax year and its closing S104 pool.
buildTaxYearSummary :: TaxYear -> [MatchedDisposal] -> S104Pool -> TaxYearSummary
buildTaxYearSummary ty disposals closingPool =
  let totals = summarizeDisposals ty disposals
      crossYearBnbQty =
        sum
          [ piece.qty
          | disp <- disposals,
            piece <- disp.matches,
            BedAndBreakfast acqDate <- [piece.rule],
            acqDate > taxYearEnd ty
          ]
   in TaxYearSummary
        { taxYear = ty,
          disposals = disposals,
          disposalCount = totals.disposalCount,
          grossProceeds = totals.grossProceeds,
          allowableCosts = totals.allowableCosts,
          totalGains = totals.totalGains,
          totalLosses = totals.totalLosses,
          netGain = totals.netGain,
          annualExemptAmount = totals.annualExemptAmount,
          taxableGainSingleCommodity = totals.taxableGain,
          closingPool = closingPool,
          physicalClosingQty = closingPool.qty - crossYearBnbQty
        }

-- | Full multi-year UK CGT calculation result for a single commodity.
data CgtReport = CgtReport
  { taxYears :: [TaxYearSummary],
    corporateActions :: [CorporateAction],
    eriEvents :: [EriDetails],
    finalPool :: S104Pool
  }
  deriving (Eq, Show)

-- | Closing Section 104 pool state for one commodity at the end of a tax year.
data CommodityYearPool = CommodityYearPool
  { commodity :: Text,
    closingPool :: S104Pool,
    physicalClosingQty :: Rational,
    activeInYear :: Bool
  }
  deriving (Eq, Show)

-- | Aggregated UK CGT figures across one or more commodities for a single tax year.
data PortfolioTaxYearSummary = PortfolioTaxYearSummary
  { taxYear :: TaxYear,
    disposals :: [MatchedDisposal],
    disposalCount :: Int,
    grossProceeds :: Rational,
    allowableCosts :: Rational,
    totalGains :: Rational,
    totalLosses :: Rational,
    netGain :: Rational,
    annualExemptAmount :: Maybe Rational,
    taxableGain :: Maybe Rational,
    closingPools :: [CommodityYearPool]
  }
  deriving (Eq, Show)

-- | Full multi-year UK CGT calculation result across a portfolio of commodities.
data PortfolioCgtReport = PortfolioCgtReport
  { commodities :: [Text],
    taxYears :: [PortfolioTaxYearSummary],
    corporateActions :: [CorporateAction],
    eriEvents :: [EriDetails],
    finalPools :: [(Text, S104Pool)]
  }
  deriving (Eq, Show)

-- | Gains across all portfolio disposals in 'TaxYear' @2024@ before 30 October 2024.
portfolioGainsBeforeAutumnBudget2024 :: PortfolioTaxYearSummary -> Rational
portfolioGainsBeforeAutumnBudget2024 ptys =
  disposalGainsWhere (< autumnBudget2024Cutoff) ptys.disposals

-- | Gains across all portfolio disposals in 'TaxYear' @2024@ on or after 30 October 2024.
portfolioGainsFromAutumnBudget2024 :: PortfolioTaxYearSummary -> Rational
portfolioGainsFromAutumnBudget2024 ptys =
  disposalGainsWhere (>= autumnBudget2024Cutoff) ptys.disposals

-- | Losses (non-negative) across all portfolio disposals in 'TaxYear' @2024@ before 30 October 2024.
portfolioLossesBeforeAutumnBudget2024 :: PortfolioTaxYearSummary -> Rational
portfolioLossesBeforeAutumnBudget2024 ptys =
  disposalLossesWhere (< autumnBudget2024Cutoff) ptys.disposals

-- | Losses (non-negative) across all portfolio disposals in 'TaxYear' @2024@ on or after 30 October 2024.
portfolioLossesFromAutumnBudget2024 :: PortfolioTaxYearSummary -> Rational
portfolioLossesFromAutumnBudget2024 ptys =
  disposalLossesWhere (>= autumnBudget2024Cutoff) ptys.disposals

-- | Errors that prevent a valid UK CGT calculation.
data CalcError
  = -- | @InsufficientShares date commodity unmatchedQty poolAvailable@
    InsufficientShares Day Text Rational Rational
  | -- | @InvalidRestructuring date commodity oldQty newQty poolQty@
    InvalidRestructuring Day Text Rational Rational Rational
  | -- | @NonPositiveTradeQuantity date commodity qty@
    NonPositiveTradeQuantity Day Text Rational
  | -- | @InvalidSpinOff date childCommodity parentCommodity reason@
    InvalidSpinOff Day Text Text Text
  | -- | @MissingEriFxRate reportingPeriodEnd distributionDate commodity isin reason@
    MissingEriFxRate Day Day Text Text Text
  deriving (Eq, Show)

-- | Render a human-readable error message for CLI output.
formatCalcError :: CalcError -> String
formatCalcError (InsufficientShares d comm unmatchedQty poolAvailable) =
  printf
    "CGT calculation error on %s for %s: cannot match %s shares from Section 104 pool (only %s available). Check for missing earlier acquisition transactions."
    (show d)
    (T.unpack comm)
    (T.unpack (formatShareQty unmatchedQty))
    (T.unpack (formatShareQty poolAvailable))
formatCalcError (InvalidRestructuring d comm oldQty newQty poolQty) =
  printf
    "CGT calculation error on %s for %s: invalid restructuring (%s -> %s) with Section 104 pool quantity %s."
    (show d)
    (T.unpack comm)
    (T.unpack (formatShareQty oldQty))
    (T.unpack (formatShareQty newQty))
    (T.unpack (formatShareQty poolQty))
formatCalcError (NonPositiveTradeQuantity d comm qty) =
  printf
    "CGT calculation error on %s for %s: trade quantity must be positive, got %s."
    (show d)
    (T.unpack comm)
    (T.unpack (formatShareQty qty))
formatCalcError (InvalidSpinOff d comm parentComm reason) =
  printf
    "CGT calculation error on %s for spin-off of %s from %s: %s."
    (show d)
    (T.unpack comm)
    (T.unpack parentComm)
    (T.unpack reason)
formatCalcError (MissingEriFxRate endDate distDate comm isinCode reason) =
  printf
    "CGT calculation error for %s (%s) ERI (period end %s, distribution %s): %s."
    (T.unpack comm)
    (T.unpack isinCode)
    (show endDate)
    (show distDate)
    (T.unpack reason)

-- | Convert a @hledger@ 'Quantity' ('Data.Decimal.Decimal') losslessly to an exact 'Rational'.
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
