-- | UK Capital Gains Tax calculation engine implementing TCGA 1992 share
-- identification and pooling rules:
--
--   * Same-day aggregation and matching (s.105(1))
--   * 30-day "Bed & Breakfast" FIFO forward matching with split normalization (s.106A(5)–(6))
--   * Section 104 pooling, stock splits/consolidations, and cross-commodity spin-off
--     cost-basis apportionment (s.104, s.127, s.129–s.130)
module Hledger.Ukcgt.Calc
  ( -- * Calculation Engine
    calculatePortfolioCgtWithEri,
    calculatePortfolioCgt,
    calculateCommodityCgtWithEri,
    calculateCommodityCgt,
    calculateCgt,

    -- * Re-exported Domain Types & Tax Year Helpers
    module Hledger.Ukcgt.Calc.Types,
    module Hledger.Ukcgt.TaxYear,
  )
where

import Data.Containers.ListUtils (nubOrd)
import qualified Data.Foldable as F
import Data.Function (on)
import Data.List (groupBy, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, addDays)
import Hledger.Ukcgt.Calc.Types
import Hledger.Ukcgt.Eri (ResolvedEri (..))
import Hledger.Ukcgt.TaxYear
import Hledger.Ukcgt.Types
  ( CgtRow (..),
    RestructuringRow (..),
    SpinOffRow (..),
    TradeRow (..),
    TradeType (..),
    cgtRowCommodity,
    rowInvolvedCommodities,
  )

data AcqItem = AcqItem
  { seqNum :: Int,
    date :: Day,
    commodity :: Text,
    remQty :: Rational,
    remCost :: Rational
  }
  deriving (Eq, Show)

data DispItem = DispItem
  { seqNum :: Int,
    date :: Day,
    commodity :: Text,
    totalQty :: Rational,
    unmatchedQty :: Rational,
    grossProceeds :: Rational,
    disposalCosts :: Rational,
    priorMatches :: [MatchPiece]
  }
  deriving (Eq, Show)

data RestructItem = RestructItem
  { seqNum :: Int,
    date :: Day,
    commodity :: Text,
    oldQty :: Rational,
    newQty :: Rational
  }
  deriving (Eq, Show)

data SpinOffItem = SpinOffItem
  { seqNum :: Int,
    date :: Day,
    commodity :: Text,
    parentCommodity :: Text,
    qty :: Rational,
    childPrice :: Rational,
    parentPrice :: Rational,
    expenses :: Rational
  }
  deriving (Eq, Show)

-- | Internal timeline event with exact 'Rational' quantities and costs.
data TimelineEvent
  = AcqEvent AcqItem
  | DispEvent DispItem
  | RestructEvent RestructItem
  | SpinOffEvent SpinOffItem
  | EriEvent ResolvedEri
  deriving (Eq, Show)

eventDate :: TimelineEvent -> Day
eventDate (AcqEvent a) = a.date
eventDate (DispEvent d) = d.date
eventDate (RestructEvent r) = r.date
eventDate (SpinOffEvent s) = s.date
eventDate (EriEvent e) = e.reportingPeriodEnd

eventSeq :: TimelineEvent -> Int
eventSeq (AcqEvent a) = a.seqNum
eventSeq (DispEvent d) = d.seqNum
eventSeq (RestructEvent r) = r.seqNum
eventSeq (SpinOffEvent s) = s.seqNum
eventSeq (EriEvent _) = maxBound

isRestructEvent :: TimelineEvent -> Bool
isRestructEvent (RestructEvent _) = True
isRestructEvent _ = False

isSpinOffEvent :: TimelineEvent -> Bool
isSpinOffEvent (SpinOffEvent _) = True
isSpinOffEvent _ = False

-- | Pool same-day acquisitions and same-day disposals and match them under TCGA 1992 s.105(1).
-- Corporate restructuring events act as intra-day boundaries so pre- and post-split
-- share quantities are never mixed without scaling. Spin-offs are not market acquisitions
-- under TCGA 1992 s.127 and pass through unchanged.
matchSameDay :: [TimelineEvent] -> [TimelineEvent]
matchSameDay =
  concatMap matchGroup . groupBy sameSession
  where
    sameSession a b =
      not (isRestructEvent a)
        && not (isRestructEvent b)
        && eventDate a == eventDate b

    matchGroup [] = []
    matchGroup [r@(RestructEvent _)] = [r]
    matchGroup grp =
      let spinOffs = [SpinOffEvent s | SpinOffEvent s <- grp]
       in spinOffs ++ case (aggregateAcqs grp, aggregateDisps grp) of
            (Nothing, Nothing) -> []
            (Just acq, Nothing) -> [AcqEvent acq]
            (Nothing, Just disp) -> [DispEvent disp]
            (Just acq, Just disp) ->
              let acqSeq' = min acq.seqNum disp.seqNum
                  dispSeq' = max acq.seqNum disp.seqNum + 1
                  matchedQty = min disp.unmatchedQty acq.remQty
                  mkAcq q c =
                    AcqEvent
                      AcqItem
                        { seqNum = acqSeq',
                          date = acq.date,
                          commodity = acq.commodity,
                          remQty = q,
                          remCost = c
                        }
                  mkDisp u ms =
                    DispEvent
                      DispItem
                        { seqNum = dispSeq',
                          date = disp.date,
                          commodity = disp.commodity,
                          totalQty = disp.totalQty,
                          unmatchedQty = u,
                          grossProceeds = disp.grossProceeds,
                          disposalCosts = disp.disposalCosts,
                          priorMatches = ms
                        }
               in if matchedQty <= 0
                    then [mkAcq acq.remQty acq.remCost, mkDisp disp.unmatchedQty disp.priorMatches]
                    else
                      let (matchedCost, remAcqQty, remAcqCost)
                            | matchedQty == acq.remQty = (acq.remCost, 0, 0)
                            | otherwise =
                                let c = acq.remCost * (matchedQty / acq.remQty)
                                 in (c, acq.remQty - matchedQty, acq.remCost - c)
                          piece = MatchPiece SameDay matchedQty matchedCost
                          disp' = mkDisp (disp.unmatchedQty - matchedQty) (disp.priorMatches ++ [piece])
                       in if remAcqQty > 0
                            then [mkAcq remAcqQty remAcqCost, disp']
                            else [disp']

    aggregateAcqs grp =
      case [a | AcqEvent a <- grp] of
        [] -> Nothing
        first : rest ->
          let allAcqs = first : rest
           in Just
                AcqItem
                  { seqNum = minimum [a.seqNum | a <- allAcqs],
                    date = first.date,
                    commodity = first.commodity,
                    remQty = sum [a.remQty | a <- allAcqs],
                    remCost = sum [a.remCost | a <- allAcqs]
                  }

    aggregateDisps grp =
      case [d | DispEvent d <- grp] of
        [] -> Nothing
        first : rest ->
          let allDisps = first : rest
           in Just
                DispItem
                  { seqNum = maximum [d.seqNum | d <- allDisps],
                    date = first.date,
                    commodity = first.commodity,
                    totalQty = sum [d.totalQty | d <- allDisps],
                    unmatchedQty = sum [d.unmatchedQty | d <- allDisps],
                    grossProceeds = sum [d.grossProceeds | d <- allDisps],
                    disposalCosts = sum [d.disposalCosts | d <- allDisps],
                    priorMatches = concat [d.priorMatches | d <- allDisps]
                  }

-- | Match remaining disposal quantities against acquisitions within the next 30 calendar days
-- in FIFO order under TCGA 1992 s.106A(5), normalizing across any intervening corporate
-- restructurings under s.106A(6).
matchBedAndBreakfast :: [TimelineEvent] -> [TimelineEvent]
matchBedAndBreakfast [] = []
matchBedAndBreakfast (ev : rest) =
  case ev of
    DispEvent disp
      | disp.unmatchedQty > 0 ->
          let cutoff = addDays 30 disp.date
              (remUnmatched, bnbPieces, rest') =
                scanWindow disp.date cutoff 1 disp.unmatchedQty rest
              disp' =
                disp
                  { unmatchedQty = remUnmatched,
                    priorMatches = disp.priorMatches ++ bnbPieces
                  }
           in DispEvent disp' : matchBedAndBreakfast rest'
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
            RestructEvent r ->
              let cumFactor' = cumFactor * (r.newQty / r.oldQty)
                  (remDisp', pieces, es') =
                    scanWindow dDisp cutoff cumFactor' remDisp es
               in (remDisp', pieces, e : es')
            AcqEvent acq
              | acq.date > dDisp && acq.remQty > 0 ->
                  let availDispUnits = acq.remQty / cumFactor
                   in if remDisp >= availDispUnits
                        then
                          let piece = MatchPiece (BedAndBreakfast acq.date) availDispUnits acq.remCost
                              acq' = AcqEvent (acq {remQty = 0, remCost = 0})
                              (remDisp', pieces, es') =
                                scanWindow dDisp cutoff cumFactor (remDisp - availDispUnits) es
                           in (remDisp', piece : pieces, acq' : es')
                        else
                          let matchedDispQty = remDisp
                              consumedAcqQty = matchedDispQty * cumFactor
                              matchedCost = acq.remCost * (consumedAcqQty / acq.remQty)
                              piece = MatchPiece (BedAndBreakfast acq.date) matchedDispQty matchedCost
                              acq' =
                                AcqEvent
                                  ( acq
                                      { remQty = acq.remQty - consumedAcqQty,
                                        remCost = acq.remCost - matchedCost
                                      }
                                  )
                           in (0, [piece], acq' : es)
            _ ->
              let (remDisp', pieces, es') =
                    scanWindow dDisp cutoff cumFactor remDisp es
               in (remDisp', pieces, e : es')

-- | Convert a single indexed 'CgtRow' into a validated 'TimelineEvent'.
rowToTimelineEvent :: (Int, CgtRow) -> Either CalcError TimelineEvent
rowToTimelineEvent (idx, Trade tr) =
  let seqNum = idx * 2
      qtyRat = quantityToRational tr.qty
      gross = quantityToRational tr.grossAmount
      incidental = quantityToRational tr.expenses + quantityToRational tr.tax
   in if qtyRat <= 0
        then Left (NonPositiveTradeQuantity tr.date tr.commodity qtyRat)
        else case tr.tradeType of
          Buy ->
            Right $
              AcqEvent
                AcqItem
                  { seqNum = seqNum,
                    date = tr.date,
                    commodity = tr.commodity,
                    remQty = qtyRat,
                    remCost = gross + incidental
                  }
          Sell ->
            Right $
              DispEvent
                DispItem
                  { seqNum = seqNum,
                    date = tr.date,
                    commodity = tr.commodity,
                    totalQty = qtyRat,
                    unmatchedQty = qtyRat,
                    grossProceeds = gross,
                    disposalCosts = incidental,
                    priorMatches = []
                  }
rowToTimelineEvent (idx, Restructuring rr) =
  let oldRat = quantityToRational rr.oldQty
      newRat = quantityToRational rr.newQty
   in if oldRat <= 0 || newRat <= 0
        then Left (InvalidRestructuring rr.date rr.commodity oldRat newRat 0)
        else
          Right $
            RestructEvent
              RestructItem
                { seqNum = idx * 2,
                  date = rr.date,
                  commodity = rr.commodity,
                  oldQty = oldRat,
                  newQty = newRat
                }
rowToTimelineEvent (idx, SpinOff sr)
  | qtyRat <= 0 = spinErr "spin-off quantity must be positive"
  | sr.commodity == sr.parentCommodity = spinErr "cannot spin off a security from itself"
  | pPrice <= 0 = spinErr ("missing market price (P directive) for parent " <> sr.parentCommodity)
  | cPrice <= 0 = spinErr ("missing market price (P directive) for " <> sr.commodity)
  | otherwise =
      Right $
        SpinOffEvent
          SpinOffItem
            { seqNum = idx * 2,
              date = sr.date,
              commodity = sr.commodity,
              parentCommodity = sr.parentCommodity,
              qty = qtyRat,
              childPrice = cPrice,
              parentPrice = pPrice,
              expenses = expRat
            }
  where
    qtyRat = quantityToRational sr.qty
    cPrice = quantityToRational sr.childPrice
    pPrice = quantityToRational sr.parentPrice
    expRat = quantityToRational sr.expenses
    spinErr msg = Left (InvalidSpinOff sr.date sr.commodity sr.parentCommodity msg)

-- | Convert indexed 'CgtRow's into validated 'TimelineEvent's in stable chronological order.
toIndexedTimelineEvents :: [(Int, CgtRow)] -> Either CalcError [TimelineEvent]
toIndexedTimelineEvents indexedRows =
  sortOn (\e -> (eventDate e, eventSeq e)) <$> traverse rowToTimelineEvent indexedRows

data PortfolioWalkItem
  = WalkSingle TimelineEvent
  | WalkSpinOffBatch Day Text [SpinOffItem]

-- | Group events for a single calendar day into ordered walk items.
-- On days without spin-offs, preserves exact event sequence (including intra-day splits),
-- with end-of-day 'EriEvent's always last (since 'eventSeq' is 'maxBound').
-- On days with spin-offs, processes acquisitions/splits first, simultaneous spin-off batches
-- grouped by parent security next, disposals after, and end-of-day ERI adjustments last.
planDayWalkItems :: [TimelineEvent] -> [PortfolioWalkItem]
planDayWalkItems [] = []
planDayWalkItems dayEvents@(firstEv : _)
  | not (any isSpinOffEvent dayEvents) = map WalkSingle dayEvents
  | otherwise =
      let preSpin =
            [ WalkSingle e
            | e <- dayEvents,
              case e of
                AcqEvent _ -> True
                RestructEvent _ -> True
                _ -> False
            ]
          spinItems = [s | SpinOffEvent s <- dayEvents]
          parentOrder = nubOrd [s.parentCommodity | s <- spinItems]
          d = eventDate firstEv
          spinBatches =
            [ WalkSpinOffBatch d p [s | s <- spinItems, s.parentCommodity == p]
            | p <- parentOrder
            ]
          postSpin = [WalkSingle e | e@(DispEvent _) <- dayEvents]
          postDayEris = [WalkSingle e | e@(EriEvent _) <- dayEvents]
       in preSpin ++ spinBatches ++ postSpin ++ postDayEris

data WalkState = WalkState
  { history :: Map Text (Map Day S104Pool),
    revDisposals :: [MatchedDisposal],
    revActions :: [CorporateAction],
    revEris :: [EriDetails],
    pools :: Map Text S104Pool
  }

emptyWalkState :: WalkState
emptyWalkState =
  WalkState
    { history = Map.empty,
      revDisposals = [],
      revActions = [],
      revEris = [],
      pools = Map.empty
    }

recordPoolState :: Text -> Day -> S104Pool -> WalkState -> WalkState
recordPoolState comm d pool st =
  st
    { history = Map.alter (Just . maybe (Map.singleton d pool) (Map.insert d pool)) comm st.history,
      pools = Map.insert comm pool st.pools
    }

stepAcquisition :: WalkState -> AcqItem -> WalkState
stepAcquisition st acq
  | acq.remQty <= 0 = st
  | otherwise =
      let cur = Map.findWithDefault emptyPool acq.commodity st.pools
          pool' = S104Pool (cur.qty + acq.remQty) (cur.cost + acq.remCost)
       in recordPoolState acq.commodity acq.date pool' st

stepRestructuring :: WalkState -> RestructItem -> Either CalcError WalkState
stepRestructuring st r =
  let cur = Map.findWithDefault emptyPool r.commodity st.pools
   in if r.oldQty <= 0 || r.newQty <= 0 || cur.qty <= 0
        then Left (InvalidRestructuring r.date r.commodity r.oldQty r.newQty cur.qty)
        else
          let factor = r.newQty / r.oldQty
              newPoolQty = cur.qty * factor
              pool' = S104Pool newPoolQty cur.cost
              action =
                RestructuringAction
                  RestructuringDetails
                    { date = r.date,
                      commodity = r.commodity,
                      oldQty = r.oldQty,
                      newQty = r.newQty,
                      oldPoolQty = cur.qty,
                      newPoolQty = newPoolQty,
                      poolCost = cur.cost
                    }
              st1 = recordPoolState r.commodity r.date pool' st
           in Right (st1 {revActions = action : st1.revActions})

stepDisposal :: WalkState -> DispItem -> Either CalcError WalkState
stepDisposal st disp =
  let cur = Map.findWithDefault emptyPool disp.commodity st.pools
   in if disp.unmatchedQty <= 0
        then
          let md =
                MatchedDisposal
                  { date = disp.date,
                    commodity = disp.commodity,
                    qty = disp.totalQty,
                    grossProceeds = disp.grossProceeds,
                    disposalCosts = disp.disposalCosts,
                    matches = disp.priorMatches,
                    poolAfter = cur
                  }
              st1 = recordPoolState disp.commodity disp.date cur st
           in Right (st1 {revDisposals = md : st1.revDisposals})
        else
          if disp.unmatchedQty > cur.qty
            then Left (InsufficientShares disp.date disp.commodity disp.unmatchedQty cur.qty)
            else
              let (allocatedCost, pool')
                    | disp.unmatchedQty == cur.qty = (cur.cost, emptyPool)
                    | otherwise =
                        let c = cur.cost * (disp.unmatchedQty / cur.qty)
                         in (c, S104Pool (cur.qty - disp.unmatchedQty) (cur.cost - c))
                  s104Piece = MatchPiece Section104 disp.unmatchedQty allocatedCost
                  md =
                    MatchedDisposal
                      { date = disp.date,
                        commodity = disp.commodity,
                        qty = disp.totalQty,
                        grossProceeds = disp.grossProceeds,
                        disposalCosts = disp.disposalCosts,
                        matches = disp.priorMatches ++ [s104Piece],
                        poolAfter = pool'
                      }
                  st1 = recordPoolState disp.commodity disp.date pool' st
               in Right (st1 {revDisposals = md : st1.revDisposals})

stepSpinOffBatch :: WalkState -> Day -> Text -> [SpinOffItem] -> Either CalcError WalkState
stepSpinOffBatch st d parentComm spinItems =
  let parentPool = Map.findWithDefault emptyPool parentComm st.pools
      firstChild = case spinItems of
        s : _ -> s.commodity
        [] -> parentComm
   in if parentPool.qty <= 0
        then
          Left $
            InvalidSpinOff
              d
              firstChild
              parentComm
              ( "parent "
                  <> parentComm
                  <> " holds 0 shares in Section 104 pool (check for missing parent acquisition)"
              )
        else
          let pPrice = case spinItems of
                s : _ -> s.parentPrice
                [] -> 0
              parentVal = parentPool.qty * pPrice
              childVals = [s.qty * s.childPrice | s <- spinItems]
              totalVal = parentVal + sum childVals
              apportionedCosts =
                [ if totalVal > 0 then parentPool.cost * (cv / totalVal) else 0
                | cv <- childVals
                ]
              totalMoved = sum apportionedCosts
              newParentCost = max 0 (parentPool.cost - totalMoved)
              newParentPool = S104Pool parentPool.qty newParentCost
              st1 = recordPoolState parentComm d newParentPool st
              applyChild curSt (s, appCost) =
                let cOld = Map.findWithDefault emptyPool s.commodity curSt.pools
                    childPool' =
                      S104Pool
                        (cOld.qty + s.qty)
                        (cOld.cost + appCost + s.expenses)
                    act =
                      SpinOffAction
                        SpinOffDetails
                          { date = d,
                            commodity = s.commodity,
                            parentCommodity = parentComm,
                            qty = s.qty,
                            parentQty = parentPool.qty,
                            parentOldCost = parentPool.cost,
                            parentNewCost = newParentCost,
                            apportionedCost = appCost,
                            childPoolAfter = childPool'
                          }
                    nextSt = recordPoolState s.commodity d childPool' curSt
                 in nextSt {revActions = act : nextSt.revActions}
           in Right (F.foldl' applyChild st1 (zip spinItems apportionedCosts))

stepEri :: WalkState -> ResolvedEri -> Either CalcError WalkState
stepEri st eri =
  let cur = Map.findWithDefault emptyPool eri.commodity st.pools
   in if cur.qty <= 0 || eri.eriPerUnitOriginal <= 0
        then Right st
        else case eri.eriPerUnitTarget of
          Left reason ->
            Left (MissingEriFxRate eri.reportingPeriodEnd eri.distributionDate eri.commodity eri.isin reason)
          Right unitTarget ->
            let totalAmt = cur.qty * unitTarget
                pool' = S104Pool cur.qty (cur.cost + totalAmt)
                details =
                  EriDetails
                    { reportingPeriodEnd = eri.reportingPeriodEnd,
                      distributionDate = eri.distributionDate,
                      commodity = eri.commodity,
                      isin = eri.isin,
                      unitsHeld = cur.qty,
                      eriPerUnitOriginal = eri.eriPerUnitOriginal,
                      originalCurrency = eri.originalCurrency,
                      eriPerUnitTarget = unitTarget,
                      totalEri = totalAmt,
                      poolCostBefore = cur.cost,
                      poolCostAfter = pool'.cost
                    }
                st1 = recordPoolState eri.commodity eri.reportingPeriodEnd pool' st
             in Right (st1 {revEris = details : st1.revEris})

-- | Walk the merged timeline chronologically across all commodities to apply Section 104
-- pooling, splits/consolidations, cross-commodity spin-off cost-basis apportionment,
-- and offshore reporting fund ERI cost uplifts (TCGA 1992 s.104, s.127, s.129–s.130;
-- SI 2009/3001 regs 94 & 99).
walkPortfolioS104 ::
  [TimelineEvent] ->
  Either
    CalcError
    ( Map Text (Map Day S104Pool),
      [MatchedDisposal],
      [CorporateAction],
      [EriDetails],
      Map Text S104Pool
    )
walkPortfolioS104 allEvents = do
  let sortedEvents = sortOn (\e -> (eventDate e, eventSeq e)) allEvents
      byDay = groupBy ((==) `on` eventDate) sortedEvents
      walkItems = concatMap planDayWalkItems byDay
  finalSt <- F.foldl' step (Right emptyWalkState) walkItems
  Right
    ( finalSt.history,
      reverse finalSt.revDisposals,
      reverse finalSt.revActions,
      reverse finalSt.revEris,
      finalSt.pools
    )
  where
    step acc item = do
      st <- acc
      case item of
        WalkSingle (AcqEvent acq) -> Right (stepAcquisition st acq)
        WalkSingle (RestructEvent r) -> stepRestructuring st r
        WalkSingle (DispEvent disp) -> stepDisposal st disp
        WalkSingle (SpinOffEvent s) -> stepSpinOffBatch st s.date s.parentCommodity [s]
        WalkSingle (EriEvent eri) -> stepEri st eri
        WalkSpinOffBatch d parentComm spinItems -> stepSpinOffBatch st d parentComm spinItems

-- | Look up the Section 104 pool state as of the end of the given date in $O(\log n)$ time.
poolAtOrBefore :: Day -> Map Day S104Pool -> S104Pool
poolAtOrBefore cutoff dayHistory =
  maybe emptyPool snd (Map.lookupLE cutoff dayHistory)

-- | Compute the physical share balance held as of the end of the given date.
physicalQtyAtOrBefore :: Day -> [TimelineEvent] -> Rational
physicalQtyAtOrBefore cutoff =
  F.foldl' step 0 . filter (\e -> eventDate e <= cutoff)
  where
    step q (AcqEvent a) = q + a.remQty
    step q (DispEvent d) = q - d.totalQty
    step q (RestructEvent r) = q * (r.newQty / r.oldQty)
    step q (SpinOffEvent s) = q + s.qty
    step q (EriEvent _) = q

-- | Calculate UK CGT across all tax years for a specific single commodity from 'CgtRow's
-- and resolved offshore reporting fund 'ResolvedEri' entries.
calculateCommodityCgtWithEri :: Text -> [ResolvedEri] -> [CgtRow] -> Either CalcError CgtReport
calculateCommodityCgtWithEri targetComm eris rows
  | null rows =
      Right
        CgtReport
          { taxYears = [],
            corporateActions = [],
            eriEvents = [],
            finalPool = emptyPool
          }
  | otherwise = do
      portReport <- calculatePortfolioCgtWithEri [targetComm] eris rows
      let summaries =
            [ TaxYearSummary
                { taxYear = ptys.taxYear,
                  disposals = ptys.disposals,
                  disposalCount = ptys.disposalCount,
                  grossProceeds = ptys.grossProceeds,
                  allowableCosts = ptys.allowableCosts,
                  totalGains = ptys.totalGains,
                  totalLosses = ptys.totalLosses,
                  netGain = ptys.netGain,
                  annualExemptAmount = ptys.annualExemptAmount,
                  taxableGainSingleCommodity = ptys.taxableGain,
                  closingPool = maybe emptyPool (.closingPool) firstClosing,
                  physicalClosingQty = maybe 0 (.physicalClosingQty) firstClosing
                }
            | ptys <- portReport.taxYears,
              let firstClosing = case ptys.closingPools of c : _ -> Just c; [] -> Nothing
            ]
          finalPool =
            case portReport.finalPools of
              (_, p) : _ -> p
              [] -> emptyPool
      Right
        CgtReport
          { taxYears = summaries,
            corporateActions = portReport.corporateActions,
            eriEvents = portReport.eriEvents,
            finalPool = finalPool
          }

-- | Calculate UK CGT across all tax years for a specific single commodity from a list of
-- 'CgtRow's (which may also include ancestor/sibling rows required for spin-off cost basis).
calculateCommodityCgt :: Text -> [CgtRow] -> Either CalcError CgtReport
calculateCommodityCgt targetComm = calculateCommodityCgtWithEri targetComm []

-- | Calculate UK CGT across all tax years from a list of 'CgtRow's for a single commodity.
--
-- When @rows@ may include ancestor commodities expanded for spin-off cost apportionment,
-- prefer 'calculateCommodityCgt' with an explicit target commodity symbol.
calculateCgt :: [CgtRow] -> Either CalcError CgtReport
calculateCgt [] =
  Right
    CgtReport
      { taxYears = [],
        corporateActions = [],
        eriEvents = [],
        finalPool = emptyPool
      }
calculateCgt rows@(firstRow : _) =
  calculateCommodityCgt (cgtRowCommodity firstRow) rows

-- | Calculate UK CGT across all tax years for a portfolio of commodities, running
-- same-day and 30-day B&B matching per commodity, walking Section 104 pools chronologically
-- across the full connected spin-off graph and applying any offshore reporting fund ERI
-- cost-basis uplifts, and projecting results to @requestedComms@.
calculatePortfolioCgtWithEri :: [Text] -> [ResolvedEri] -> [CgtRow] -> Either CalcError PortfolioCgtReport
calculatePortfolioCgtWithEri requestedComms eris rows = do
  let cleanRequested = nubOrd [c | c <- requestedComms, not (T.null c)]
      discoveredFromRows = nubOrd (map cgtRowCommodity rows)
      displayComms
        | not (null cleanRequested) = cleanRequested
        | otherwise = discoveredFromRows
      calcComms = nubOrd (displayComms ++ concatMap rowInvolvedCommodities rows)
      calcSet = Set.fromList calcComms
      indexedRows = zip [0 :: Int ..] rows
      rowsByComm =
        foldr
          (\ir@(_, r) m -> Map.insertWith (++) (cgtRowCommodity r) [ir] m)
          Map.empty
          indexedRows
      prepareComm comm = do
        rawEvents <- toIndexedTimelineEvents (Map.findWithDefault [] comm rowsByComm)
        let matchedEvents = matchBedAndBreakfast (matchSameDay rawEvents)
        Right (comm, rawEvents, matchedEvents)
  prepared <- traverse prepareComm calcComms
  let rawByComm = Map.fromList [(c, raw) | (c, raw, _) <- prepared]
      relevantEris =
        sortOn
          (\e -> (e.reportingPeriodEnd, e.commodity))
          [e | e <- eris, Set.member e.commodity calcSet]
      allMatchedEvents =
        concat [matched | (_, _, matched) <- prepared] ++ map EriEvent relevantEris
  (histByComm, allDisposals, allActions, allEris, finalPoolsMap) <- walkPortfolioS104 allMatchedEvents
  let displaySet = Set.fromList displayComms
      visibleDisposals = [d | d <- allDisposals, Set.member d.commodity displaySet]
      visibleActions =
        sortOn
          (\ca -> (corporateActionDate ca, corporateActionCommodities ca))
          [ ca
          | ca <- allActions,
            any (`Set.member` displaySet) (corporateActionCommodities ca)
          ]
      visibleEris =
        sortOn
          (\e -> (e.distributionDate, e.commodity, e.reportingPeriodEnd))
          [e | e <- allEris, Set.member e.commodity displaySet]
      disposalYears =
        Set.toAscList $
          Set.fromList [taxYearOf d.date | d <- visibleDisposals]
      buildYear ty =
        let endDay = taxYearEnd ty
            yearDisposals =
              sortOn
                (\d -> (d.date, d.commodity))
                [d | d <- visibleDisposals, taxYearOf d.date == ty]
            totals = summarizeDisposals ty yearDisposals
            closingPools =
              [ CommodityYearPool
                  { commodity = comm,
                    closingPool = poolAtOrBefore endDay (Map.findWithDefault Map.empty comm histByComm),
                    physicalClosingQty = physicalQtyAtOrBefore endDay rawEvents,
                    activeInYear =
                      any (\e -> taxYearOf (eventDate e) == ty) rawEvents
                        || any
                          (\ca -> taxYearOf (corporateActionDate ca) == ty && comm `elem` corporateActionCommodities ca)
                          visibleActions
                        || any
                          (\e -> e.commodity == comm && (taxYearOf e.reportingPeriodEnd == ty || taxYearOf e.distributionDate == ty))
                          visibleEris
                  }
              | comm <- displayComms,
                let rawEvents = Map.findWithDefault [] comm rawByComm
              ]
         in PortfolioTaxYearSummary
              { taxYear = ty,
                disposals = yearDisposals,
                disposalCount = totals.disposalCount,
                grossProceeds = totals.grossProceeds,
                allowableCosts = totals.allowableCosts,
                totalGains = totals.totalGains,
                totalLosses = totals.totalLosses,
                netGain = totals.netGain,
                annualExemptAmount = totals.annualExemptAmount,
                taxableGain = totals.taxableGain,
                closingPools = closingPools
              }
      finalPools =
        [ (comm, Map.findWithDefault emptyPool comm finalPoolsMap)
        | comm <- displayComms
        ]
  Right
    PortfolioCgtReport
      { commodities = displayComms,
        taxYears = map buildYear disposalYears,
        corporateActions = visibleActions,
        eriEvents = visibleEris,
        finalPools = finalPools
      }

-- | Calculate UK CGT across all tax years for a portfolio of commodities without ERI data.
calculatePortfolioCgt :: [Text] -> [CgtRow] -> Either CalcError PortfolioCgtReport
calculatePortfolioCgt requestedComms = calculatePortfolioCgtWithEri requestedComms []
