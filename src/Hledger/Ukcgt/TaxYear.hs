-- | UK tax year calendar arithmetic (6 April to 5 April) and statutory
-- Capital Gains Tax Annual Exempt Amounts.
module Hledger.Ukcgt.TaxYear
  ( TaxYear (..),
    taxYearOf,
    taxYearStart,
    taxYearEnd,
    formatTaxYear,
    annualExemptAmount,
    sa108ProceedsThreshold,
    autumnBudget2024Cutoff,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, fromGregorian, toGregorian)
import Text.Printf (printf)

-- | UK tax year identified by the calendar year in which it begins.
-- For example, @TaxYear 2025@ runs from @2025-04-06@ to @2026-04-05@ inclusive.
newtype TaxYear = TaxYear {startYear :: Integer}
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
--
--   * <https://www.gov.uk/guidance/capital-gains-tax-rates-and-allowances#tax-free-allowances-for-capital-gains-tax>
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

-- | Statutory UK Self Assessment (@SA108@) disposal-proceeds reporting threshold in GBP
-- for individuals already required to file a Self Assessment return (TCGA 1992 s.8C):
-- fixed at @£50,000@ from @2023/24@ onwards (Finance (No. 2) Act 2023 s.39), and
-- @4 × AEA@ in @2008/09@–@2022/23@.
sa108ProceedsThreshold :: TaxYear -> Maybe Rational
sa108ProceedsThreshold ty
  | ty >= TaxYear 2023 = Just 50000
  | otherwise = (* 4) <$> annualExemptAmount ty

-- | Date on which Autumn Budget 2024 increased UK CGT main rates (10%\/20% -> 18%\/24%).
autumnBudget2024Cutoff :: Day
autumnBudget2024Cutoff = fromGregorian 2024 10 30
