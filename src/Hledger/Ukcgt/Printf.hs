{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Hledger.Ukcgt.Printf () where

import Data.Decimal (Decimal, DecimalRaw (..), roundTo)
import Data.Maybe (fromMaybe)
import Hledger.Data.Types (Quantity)
import Text.Printf
  ( FieldFormat (..),
    FieldFormatter,
    FormatAdjustment (..),
    FormatSign (..),
    PrintfArg (..),
    formatRealFloat,
    formatString,
  )

-- | Shift the decimal point of a 'Decimal' by @k@ places (multiplying by @10^k@).
shiftDecimal :: Int -> Decimal -> Decimal
shiftDecimal k (Decimal places mant)
  | p' >= 0 = Decimal (fromIntegral p') mant
  | otherwise = Decimal 0 (mant * (10 :: Integer) ^ negate p')
  where
    p' = fromIntegral places - k

-- | Format a non-negative 'Decimal' in exponential notation (@%e@ / @%E@).
formatExponential :: Char -> Maybe Int -> Decimal -> String
formatExponential eChar mPrec (Decimal places 0) =
  show (roundDecimal mPrec (Decimal places 0)) ++ [eChar, '0']
formatExponential eChar mPrec d@(Decimal places mant) =
  show finalScaled ++ [eChar] ++ show finalExp
  where
    -- Base-10 exponent so that 1 <= d * 10^(-exp0) < 10
    exp0 = length (show mant) - 1 - fromIntegral places
    rounded0 = roundDecimal mPrec (shiftDecimal (negate exp0) d)
    -- If rounding pushed the significand to 10 (e.g. 9.99 at %.1e -> 10.0),
    -- shift one more place and increment the exponent.
    (finalScaled, finalExp)
      | rounded0 >= 10 = (roundDecimal mPrec (shiftDecimal (negate (exp0 + 1)) d), exp0 + 1)
      | otherwise = (rounded0, exp0)

roundDecimal :: Maybe Int -> Decimal -> Decimal
roundDecimal mPrec d = maybe d (\p -> roundTo (fromIntegral p) d) mPrec

-- Allow using Quantity/Decimal in printf without losing precision.
instance PrintfArg Quantity where
  formatArg :: Quantity -> FieldFormatter
  formatArg q fmt
    | fmt.fmtChar `elem` ['f', 'F', 'g', 'G', 'e', 'E'] =
        let absStr
              | fmt.fmtChar `elem` ['e', 'E'] = formatExponential fmt.fmtChar fmt.fmtPrecision (abs q)
              | otherwise = show $ roundDecimal fmt.fmtPrecision (abs q)
            signChar
              | q < 0 = "-"
              | otherwise = case fmt.fmtSign of
                  Just SignPlus -> "+"
                  Just SignSpace -> " "
                  Nothing -> ""
            rawVal = signChar ++ absStr
            paddingLen = max 0 (fromMaybe 0 fmt.fmtWidth - length rawVal)
            isZeroPad = case fmt.fmtAdjust of
              Just ZeroPad -> True
              _ -> False
            isLeftAdjust = case fmt.fmtAdjust of
              Just LeftAdjust -> True
              _ -> False
            padding = replicate paddingLen (if isZeroPad then '0' else ' ')
            formatted
              | isZeroPad = signChar ++ padding ++ absStr
              | isLeftAdjust = rawVal ++ padding
              | otherwise = padding ++ rawVal
         in formatString formatted (fmt {fmtChar = 's', fmtPrecision = Nothing})
    | otherwise = formatRealFloat (realToFrac q :: Double) fmt
