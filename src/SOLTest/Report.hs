-- | Building the final test report and computing statistics.
--
-- This module assembles a 'TestReport' from the results of test execution,
-- computes aggregate statistics, and builds the per-category success-rate
-- histogram.
module SOLTest.Report
  ( buildReport,
    groupByCategory,
    computeStats,
    computeHistogram,
    rateToBin,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import SOLTest.Types

-- ---------------------------------------------------------------------------
-- Top-level report assembly
-- ---------------------------------------------------------------------------

-- | Assemble the complete 'TestReport'.
--
-- Parameters:
--
-- * @discovered@ – all 'TestCaseDefinition' values that were successfully parsed.
-- * @unexecuted@ – tests that were not executed for any reason (filtered, malformed, etc.).
-- * @executionResults@ – 'Nothing' in dry-run mode; otherwise the map of test
--   results keyed by test name.
-- * @selected@ – the tests that were selected for execution (used for stats).
-- * @foundCount@ – total number of @.test@ files discovered on disk.
buildReport ::
  [TestCaseDefinition] ->
  Map String UnexecutedReason ->
  Maybe (Map String TestCaseReport) ->
  [TestCaseDefinition] ->
  Int ->
  TestReport
buildReport discovered unexecuted mResults selected foundCount =
  let mCategoryResults = fmap (groupByCategory selected) mResults
      stats = computeStats foundCount (length discovered) (length selected) mCategoryResults
   in TestReport
        { trDiscoveredTestCases = discovered,
          trUnexecuted = unexecuted,
          trResults = mCategoryResults,
          trStats = stats
        }

-- ---------------------------------------------------------------------------
-- Grouping and category reports
-- ---------------------------------------------------------------------------

-- | Group a flat map of test results into a map of 'CategoryReport' values,
-- one per category.
--
-- The @definitions@ list is used to look up each test's category and points.
--
-- FLP: Implement this function. The following functions may (or may not) come in handy:
--      @Map.fromList@, @Map.foldlWithKey'@, @Map.empty@, @Map.lookup@, @Map.insertWith@,
--      @Map.map@, @Map.fromList@
groupByCategory ::
  [TestCaseDefinition] ->
  Map String TestCaseReport ->
  Map String CategoryReport
groupByCategory definitions results =
  Map.foldlWithKey' accumulate Map.empty results
  where
    defMap = Map.fromList [(tcdName def, def) | def <- definitions]
    
    accumulate catMap testName testReport =
      case Map.lookup testName defMap of
        Nothing -> catMap 
        Just testDef ->
          let category = tcdCategory testDef
              points = tcdPoints testDef
              passedPoints = if tcrResult testReport == Passed then points else 0
              newReport = CategoryReport
                { crTotalPoints = points,
                  crPassedPoints = passedPoints,
                  crTestResults = Map.singleton testName testReport
                }
          in Map.insertWith mergeReports category newReport catMap
    
    mergeReports new existing = CategoryReport
      { crTotalPoints = crTotalPoints existing + crTotalPoints new,
        crPassedPoints = crPassedPoints existing + crPassedPoints new,
        crTestResults = Map.union (crTestResults existing) (crTestResults new)
      }

-- ---------------------------------------------------------------------------
-- Statistics
-- ---------------------------------------------------------------------------

-- | Compute the 'TestStats' from available information.
--
-- FLP: Implement this function. You'll use @computeHistogram@ here.
computeStats ::
  -- | Total @.test@ files found on disk.
  Int ->
  -- | Number of successfully parsed tests.
  Int ->
  -- | Number of tests selected after filtering.
  Int ->
  -- | Category reports (Nothing in dry-run mode).
  Maybe (Map String CategoryReport) ->
  TestStats
computeStats foundCount loadedCount selectedCount mCategoryResults =
  let 
      passedCount = case mCategoryResults of
                      Nothing -> 0  
                      Just catResults -> 
                        sum [Map.size (Map.filter ((== Passed) . tcrResult) (crTestResults cat)) 
                             | cat <- Map.elems catResults]
      histogram = case mCategoryResults of
                    Nothing -> Map.fromList [(show i ++ "." ++ show j, 0) | i <- [0], j <- [0..9]]
                    Just catResults -> computeHistogram catResults
  in TestStats
       { tsFoundTestFiles = foundCount,
         tsLoadedTests = loadedCount,
         tsSelectedTests = selectedCount,
         tsPassedTests = passedCount,
         tsHistogram = histogram
       }

-- ---------------------------------------------------------------------------
-- Histogram
-- ---------------------------------------------------------------------------

-- | Compute the success-rate histogram from the category reports.
--
-- For each category, the relative pass rate is:
--
-- @rate = passed_test_count \/ total_test_count@
--
-- The rate is mapped to a bin key (@\"0.0\"@ through @\"0.9\"@) and the count
-- of categories in each bin is accumulated. All ten bins are always present in
-- the result, even if their count is 0.
--
-- FLP: Implement this function.
computeHistogram :: Map String CategoryReport -> Map String Int
computeHistogram categories = 
  let 
      emptyHist = Map.fromList [(show i ++ "." ++ show j, 0) | i <- [0], j <- [0..9]]
      rates = Map.map computeRate categories
      bins = Map.map rateToBin rates
      
      binCounts = Map.fromListWith (+) [(bin, 1) | bin <- Map.elems bins]
      
  in Map.union binCounts emptyHist
  where
    computeRate catReport = 
      let totalTests = Map.size (crTestResults catReport)
          passedTests = Map.size (Map.filter ((== Passed) . tcrResult) (crTestResults catReport))
      in if totalTests == 0 then 0.0 else fromIntegral passedTests / fromIntegral totalTests

-- | Map a pass rate in @[0, 1]@ to a histogram bin key.
--
-- Bins are defined as @[0.0, 0.1)@, @[0.1, 0.2)@, ..., @[0.9, 1.0]@.
-- A rate of exactly @1.0@ maps to the @\"0.9\"@ bin.
rateToBin :: Double -> String
rateToBin rate =
  let binIndex = min 9 (floor (rate * 10) :: Int)
      -- Format as "0.N" for bin index N
      whole = binIndex `div` 10
      frac = binIndex `mod` 10
   in show whole ++ "." ++ show frac
