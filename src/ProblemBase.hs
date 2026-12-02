
{-|
  Module : ProblemBase
  Library for testing wani

  = When adding new Q ...
  * Create a new file from minimum.hs
  * Create functions for the assumed Qs
  * Add the created function to the `yes` or `notYes` array
  * Import the new file to Main.hs
  * Add `yes` and `notYes` to Main.test
-}
{-# LANGUAGE OverloadedStrings #-}
module ProblemBase(
  -- * Types
  TestType,
  -- * Sigs
  p,
  q,
  r,
  sigEs,
  -- * Functions
  execute,
  executeWithDNE,
  executeWithDepth,
  executeWithDNEDepth,
  executeWithEFQDepth,
  executeTimeWithDepth,
  executeWithOracle,
  executeWithEFQOracle,
  executeWithTerm,
  -- * Test
  checkTests,
  checkTestsIO
)
 where
import DTS.Prover.Wani.Prove (prove',proveWithTerm)
import qualified Control.Monad.Trans.Class as ListT
import qualified ListT as ListT
import DTS.Prover.Wani.WaniBase as WB
import Control.Monad (forM)
import Control.Monad.Trans (lift)
import qualified Data.Time as TIME
import ListT (ListT,null,fromFoldable)               --list-t
import qualified Interface.Tree as I
import qualified DTS.QueryTypes as QT
import qualified DTS.DTTdeBruijn as U
import qualified Data.Maybe as M

type ProofSearchResult = ListT IO (I.Tree QT.DTTrule (U.Judgment))
type TestType = (Bool,ProofSearchResult) -- ^ (predicted,result)

oracleForTest :: U.ConName -> U.ConName -> Float
oracleForTest small big =
  case (small,big) of
    ("udon","noodle") -> 0.51
    ("customer","human") -> 0.51
    ("prof","female") -> 0.51
    ("aProf","female") -> 0.51
    ("ringo","fruit") -> 0.51
    ("broccoli","vegetable") -> 0.51
    ("りんご","果物") -> 0.51
    ("ブロッコリー","野菜") -> 0.51
    ("cola","juice") -> 0.51
    _ -> 0.1

-- testWithArrow :: A.SAEnv -> A.AEnv -> A.Arrowterm -> Int -> ProofSearchResult
-- testWithArrow sig var arrowtype maxDepth =
--   let 
--     setting = WB.settingDef{WB.maxdepth = maxDepth,WB.maxtime = 100000,WB.debug = 2}
--     ioResult = searchProofWithIncrementalDepth sig var arrowtype 1 setting (Just 10) 1 (M.Just maxDepth)
--   in ListT.lift ioResult >>= \result ->
--     ListT.fromFoldable (map A.aTreeTojTree' (WB.trees result))

-- searchProofWithIncrementalDepth :: A.SAEnv -> A.AEnv -> WB.AType -> WB.Depth -> WB.Setting -> M.Maybe Time.NominalDiffTime ->  Int -> M.Maybe Int-> IO WB.Result


executeWithDepthMode :: Int
  -> Maybe QT.LogicSystem
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithDepthMode = executeWithDepthModeOracle False

executeWithDepthModeOracle :: Bool
  -> Int
  -> Maybe QT.LogicSystem
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithDepthModeOracle enableOracle depth mode = prove' QT.defaultProofSearchSetting{QT.maxDepth=Just depth,QT.maxTime=Just 600000000,QT.logicSystem=mode,QT.oracle = M.Just oracleForTest,QT.enableEquality=True}

executeWithOracle :: Int
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithOracle depth = executeWithDepthModeOracle True depth Nothing 

executeWithEFQOracle :: Int
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithEFQOracle depth = executeWithDepthModeOracle True depth (Just QT.Intuitionistic) 


executeWithMode :: Maybe QT.LogicSystem
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithMode = executeWithDepthMode 5

-- | To test with DNE
executeWithDNE ::  U.ProofSearchQuery -> ProofSearchResult
executeWithDNE = executeWithDNEDepth 9

-- -- | To test with default setting
execute :: U.ProofSearchQuery -> ProofSearchResult
execute = executeWithDNE

-- | To test with depth tuning
executeWithDepth :: Int
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithDepth depth = executeWithDepthMode depth Nothing

-- -- | To test with DNE and depth tuning
executeWithDNEDepth :: Int
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithDNEDepth depth = executeWithDepthMode depth (Just QT.Classical)

-- -- | To test with EFQ and depth tuning
executeWithEFQDepth :: Int
  -> U.ProofSearchQuery
  -> ProofSearchResult
executeWithEFQDepth depth = executeWithDepthMode depth (Just QT.Intuitionistic)

-- | To test the search guided by a proof term
executeWithTerm :: Int
  -> U.ProofSearchQuery
  -> U.Preterm
  -> ProofSearchResult
executeWithTerm depth query term =
  lift (proveWithTerm QT.defaultProofSearchSetting{QT.maxDepth=Just depth} query term) >>= fromFoldable

-- | To test time with depth tuning 
executeTimeWithDepth :: TestType
  -> IO()
executeTimeWithDepth test = do
  start <- TIME.getCurrentTime
  let (_,r) = test
  putStrLn "a" -- (show r) -- No instance for (Show (U.Judgment DTS.Labels.DTT))
  end <- TIME.getCurrentTime
  putStrLn (show$TIME.diffUTCTime end start)

-- -- | constant term, p
p :: U.Preterm
p = U.Con "p"

-- | constant term, q
q :: U.Preterm
q = U.Con "q"

-- | constant term, r
r :: U.Preterm
r = U.Con "r"

-- | constant List
sigEs :: U.Signature
sigEs = [("r",U.Type),("q",U.Type),("p",U.Type)]

-- | Used to perform a batch of tests
checkTests :: [TestType] -> IO Bool 
checkTests ts = do
  results <- forM ts $ \(predicted,result) -> do
    isNull <- ListT.null result
    return $ predicted == not isNull
  return $ and results

checkTestsIO :: [IO TestType] -> IO Bool
checkTestsIO tsIO = do
  ts <- sequence tsIO
  checkTests ts