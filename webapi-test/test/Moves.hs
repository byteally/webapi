{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeOperators #-}
-- | A scenario's moves against a toy platform (zenbridge #2714): an
-- order's 850 is acknowledged by an 855, and the buggy platform does not
-- acknowledge a replacement (BEG01 05), as zenbridge #2698 did not.
--
-- Two moves: @send850@ makes an order with a fresh PO, @replace850@ picks
-- an acknowledged order and sends its replacement. The judge asks for the
-- documents of the case's own orders (zenbridge #2757), the host answers
-- with those; the track's @stageOf@ reads an order's stage off
-- them, and a check at @855 sent@ holds one 855 per 850 the moves sent.
--
-- One section has an app of its own, one route that echoes its path
-- (zenbridge #2715): a move's own steps, as its host is handed them, with
-- a call among them. Then the host's word on a move once its checks have
-- run, the evidence it attaches to a move, and its being told that a case
-- begins. The last is a recorder that waits before each move (zenbridge
-- #2721), and what a check's record says of the thing it is about: its
-- name as its track gives it (zenbridge #2918) and the two stages a stage
-- check compared. Then what a judge asks (zenbridge #2757): the host's
-- observing step is handed it, a judge that cannot ask leaves its move
-- inconclusive, and a check's record says what it was judged from.
module Main (main) where

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.MVar (newEmptyMVar, takeMVar)
import           Control.Exception (AllocationLimitExceeded (..), evaluate, try)
import           Control.Monad (forM, unless, void, when)
import           System.Mem (getAllocationCounter)
import           Test.WebApi.Budget
import           Control.Monad.IO.Class (liftIO)
import           Data.Aeson (Value, object, toJSON, (.=))
import           Data.IORef
import           Data.List (isInfixOf, nub, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Typeable (Proxy (..), cast, gcast)
import           System.Exit (exitFailure)
import qualified Test.QuickCheck as QC
import           System.Timeout (timeout)
import           Test.QuickCheck.DynamicLogic (DL, action, runDL)
import           Test.QuickCheck.DynamicLogic.Internal (DynFormula (..), DynLogicTest (..), generateDLTest)
import           Test.QuickCheck.Random (mkQCGen)
import           Test.QuickCheck.StateModel (Any (..), HasVariables (..), LookUp, initialAnnotatedState, initialState)
import           Test.WebApi (ClientRequest (..), WebApiSessionsConfig, addApp, emptyApp, runWebApis)
import           Test.WebApi.Case (CaseItem (..), CaseRecord (..), MoveRecord (..), PickPlace (..), PickRecord (..), caseFormat)
import           Test.WebApi.DynamicLogic
import           Test.WebApi.Moves
import           Test.WebApi.Replay (caseItemsOf, replayTest, webApiReplayHooks)
import           Test.WebApi.Stepwise
import           Test.WebApi.Trace
import           WebApi.Contract
import           WebApi.Server

-- ---------------------------------------------------------------------------
-- The platform under test

data Doc = Doc {kind :: Text, po :: Text, purpose :: Text}
  deriving (Show, Eq)

-- | The platform keeps its documents across cases, as a real one does: a
-- check reads only its own orders' (by PO).
data Platform = Platform
  { docs :: IORef [Doc]
  , orderCount :: IORef Int
  , buggy :: Bool
  , settles :: Bool
  , stallAt :: Maybe Int
    -- ^ the order whose 850 the platform takes a long while over
  , heavy :: Bool
    -- ^ every 850 costs its sender a lot of allocation
  , atSettle :: IO ()
    -- ^ run as a move's settle step begins
  , spreads :: Bool
    -- ^ a second fault, which the first one sets off: once a replacement
    -- has gone unacknowledged, every new order is answered with a stray 999
  , twice :: IORef Bool
    -- ^ the second fault is on
  }

-- | An 850 arrives; the platform acknowledges it, except a replacement
-- when it is buggy.
receive :: Platform -> Text -> Text -> IO ()
receive Platform {docs, buggy, spreads, twice} p purp = do
  stray <- readIORef twice
  modifyIORef' docs (++ [Doc {kind = "850", po = p, purpose = purp}])
  unless (buggy && purp == "05") $
    modifyIORef' docs (++ [Doc {kind = "855", po = p, purpose = purp}])
  -- the second fault: a new order also answered with a 999 nobody asked for (its stage and its counts read as they should)
  when (stray && purp == "00") $
    modifyIORef' docs (++ [Doc {kind = "999", po = p, purpose = purp}])
  when (buggy && spreads && purp == "05") (writeIORef twice True)

-- | An original 850: the PO is the sender's fresh value, made unique here
-- (two cases may draw their tokens in the same millisecond).
receiveNew :: Platform -> Text -> IO Text
receiveNew pf@Platform {orderCount, stallAt, heavy} token = do
  k <- atomicModifyIORef' orderCount (\c -> (c + 1, c + 1))
  when heavy (heavyWork k)
  when (stallAt == Just k) (threadDelay 30000000)
  let p = token <> "/" <> T.pack (show k)
  receive pf p "00"
  pure p

-- | What the scenario's judge asks the host to read (zenbridge #2757): the
-- documents of these POs, the case's own orders'. It also carries the
-- things the move made or picked, as the engine gave them to the judge.
data Asked = Asked {pos :: Set.Set Text, touched :: Set.Set ThingId}
  deriving (Show, Eq)

-- | The host observes what it is asked: the documents of the POs asked,
-- and no other case's, however many the platform holds.
host :: Platform -> MoveHost '[]
host Platform {docs, settles, atSettle} = defMoveHost
  { settle = \_ _ -> liftIO atSettle >> pure (if settles then Right () else Left "the platform is still busy")
  , observe = \_ (SomeAsk a) -> case cast a of
      Just Asked {pos} -> liftIO (Right . SomeObservation . filter (\Doc {po} -> Set.member po pos) <$> readIORef docs)
      Nothing -> pure (Left "the host was asked something it does not read")
  , hostChecks = const []
  }

-- ---------------------------------------------------------------------------
-- The scenario

type St s = ApiState s () NoXState '[]

orders :: Track
orders = Track
  { name = "orders"
  , stages = ["850 arrives", "855 sent"]
  , refusals = Set.empty
  , answers = [Answer {from = "850 arrives", to = "855 sent", when = Nothing, label = Nothing}]
  }

poOf :: LookUp -> Thing -> Either Text Text
poOf lkp Thing {value = SomeVal v} = case gcast v of
  Just (pv :: Val Text) -> resolveVal lkp pv
  Nothing -> Left "an order's value is its PO"

count :: Text -> Text -> [Doc] -> Int
count k p ds = length [ () | Doc {kind, po} <- ds, kind == k, po == p ]

judge :: Judge
judge = Judge
  { asks = \lkp Judged {prediction = p, touched = moved} -> (\ps -> Asked {pos = Set.fromList ps, touched = moved}) <$> traverse (poOf lkp) (predictedThings p)
  , stageReads = M.singleton "orders" ["sent", "acknowledged"]
  , checkReads = M.fromList [("one-855-per-850", ["acknowledged"]), ("an 850 per move", ["sent"]), ("no stray 999", ["strays"])]
  , stageOf = M.singleton "orders" $ StageOf $ \lkp ds t -> do
      p <- poOf lkp t
      let sent = count "850" p ds
      pure (if sent > 0 && count "855" p ds == sent then "855 sent" else "850 arrives")
  , nameOf = M.singleton "orders" $ NameOf $ \lkp t -> ("PO " <>) <$> poOf lkp t
  , atStage =
      [ ( "one-855-per-850", ("orders", "855 sent"), ThingCheck $ \lkp _ t@Thing {movesOn} ds -> do
            p <- poOf lkp t
            let acks = count "855" p ds
                sends = length (filter (`elem` ["send850", "replace850"]) movesOn)
            if acks == sends then Right () else Left (T.pack (show acks <> " 855s for " <> show sends <> " 850s sent")) ) ]
  , afterMove = []
  , always =
      [ ( "an 850 per move", PredictionCheck $ \lkp p ds ->
            let ours = Set.fromList [ x | t <- predictedThings p, Right x <- [poOf lkp t] ]
                moved = sum [ length movesOn | Thing {movesOn} <- predictedThings p ]
                seen = length [ () | Doc {kind = "850", po} <- ds, Set.member po ours ]
            in if moved == seen then Right () else Left (T.pack (show seen <> " 850s seen, " <> show moved <> " sent")) )
      , ( "no stray 999", PredictionCheck $ \lkp p ds ->
            let ours = Set.fromList [ x | t <- predictedThings p, Right x <- [poOf lkp t] ]
                strays = length [ () | Doc {kind = "999", po} <- ds, Set.member po ours ]
            in if strays == 0 then Right () else Left (T.pack (show strays <> " 999s for the case's orders")) ) ]
  }

info :: Text -> StepInfo
info nm = StepInfo {trail = ["orders", "partner", nm], summary = nm, name = Just nm}

-- | A glue step: the 850 sent; its value is the order's PO.
sendStep :: Platform -> Text -> (Text -> IO Text) -> Val Text -> DL (St s) (Val Text)
sendStep _ nm send pv = fmap (Var id) $ action $ mkWebApiAction $
  EffectCall (T.unpack nm) (Just (info nm)) (getAllVariables pv) $ \lkp -> case resolveVal lkp pv of
    Right p -> Right <$> liftIO (send p)
    Left why -> pure (Left why)

send850 :: Platform -> DL (St s) ()
send850 pf = move Move
  { name = "send850", info = info "send850", picked = [], makes = [("orders", "850 arrives")]
  , body = do
      token <- freshM "po"
      rush <- genValM (QC.arbitrary :: QC.Gen Bool) QC.shrink
      pv <- sendStep pf "send850" (receiveNew pf) token
      pure MoveBody {values = [SomeVal pv], labels = if rush then Set.singleton "rush" else Set.empty, uses = Set.empty}
  , tracks = M.singleton "orders" orders, judge, budget = 1 }

replace850 :: Platform -> DL (St s) ()
replace850 pf = do
  o <- pickAt "orders" "855 sent" (\_ _ -> True)
  move Move
    { name = "replace850", info = info "replace850", picked = [(o, Just "850 arrives")], makes = []
    , body = do
        pv <- either (fail . T.unpack) pure (thingPo o)
        _ <- sendStep pf "replace850" (\p -> p <$ receive pf p "05") pv
        pure MoveBody {values = [], labels = Set.empty, uses = Set.empty}
    , tracks = M.singleton "orders" orders, judge, budget = 1 }
  where
    thingPo Thing {value = SomeVal v} = maybe (Left "an order's value is its PO") Right (gcast v)

scenario :: Platform -> Double -> DL (St s) ()
scenario pf replaceWeight = anyMoves 6 [(3, send850 pf), (replaceWeight, replace850 pf)]

model :: Platform -> WebApiGlobalStateModel () NoXState '[]
model pf = modelOf (host pf)

-- | The toy model, its moves settled, observed and judged by the host given.
modelOf :: MoveHost '[] -> WebApiGlobalStateModel () NoXState '[]
modelOf h = WebApiGlobalStateModel
  { appAribitaryAction = \_ _ -> pure (Some (mkWebApiAction (ModelOnly "nothing" id)))
  , appInitState = ApiState
      { apiState = mempty, namedEntityTyped = mempty, defaultContext = Nothing, currentContext = Nothing
      , xActionState = initialState, generateFrom = Nothing, classTypes = mempty, prediction = emptyPrediction }
  , appStageOf = noStage
  , appRedraw = noRedraw
  , appMoveHost = h
  }

-- ---------------------------------------------------------------------------
-- Running it

newPlatform :: Bool -> Bool -> IO Platform
newPlatform b s = do
  r <- newIORef []
  c <- newIORef 0
  t <- newIORef False
  pure Platform {docs = r, orderCount = c, buggy = b, settles = s, stallAt = Nothing, heavy = False, atSettle = pure (), spreads = False, twice = t}

-- | The scenario run, traced: QuickCheck's result and the run's trace.
run :: Platform -> Double -> Int -> IO (QC.Result, RunTrace)
run = runTo Nothing

-- | 'run', what is recorded handed to a sink as it happens.
runTo :: Maybe (TraceEvent -> IO ()) -> Platform -> Double -> Int -> IO (QC.Result, RunTrace)
runTo out pf = runHost (host pf) out pf

-- | 'runTo', against a host of the test's own.
runHost :: MoveHost '[] -> Maybe (TraceEvent -> IO ()) -> Platform -> Double -> Int -> IO (QC.Result, RunTrace)
runHost h out pf w n = do
  rec <- maybe newRecorderFor newRecorderTo out "toy" "orders" ["rush"]
  res <- reify (modelOf h) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = n, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLTraced rec ps (runWebApis emptyApp) (scenario @s pf w))
  (,) res <$> readRunTrace rec

-- | The cases replayed against a platform.
replay :: Platform -> [CaseRecord] -> IO [ReplayRecord]
replay pf = replayHost (host pf) pf

-- | 'replay', against a host of the test's own.
replayHost :: MoveHost '[] -> Platform -> [CaseRecord] -> IO [ReplayRecord]
replayHost h pf cases = do
  rec <- newRecorderFor "toy" "orders" []
  reify (modelOf h) $ \(ps :: Proxy s) -> replayCasesDL rec ps (runWebApis emptyApp) (scenario @s pf 1) cases
  RunTrace {replays} <- readRunTrace rec
  pure replays

check :: String -> Bool -> IO Bool
check what ok = do
  putStrLn ((if ok then "  ok   " else "  FAIL ") ++ what)
  pure ok

main :: IO ()
main = do
  results <- sequence
    [ soundPlatform
    , buggyPlatform
    , otherFault
    , unsettledPlatform
    , cutRun
    , budgetRuns
    , sinkRuns
    , sinkCut
    , handedMoves
    , hostWord
    , evidenceRuns
    , caseBeginsRuns
    , beforeMoveRuns
    , walkParity
    , steppedCases
    , steppedRuns
    , chosenPlays
    , namedChecks
    , askedReads
    ]
  unless (and (concat results)) exitFailure

soundPlatform :: IO [Bool]
soundPlatform = do
  putStrLn "a sound platform:"
  pf <- newPlatform False True
  (res, RunTrace {cases, moves, labels, firstFailure}) <- run pf 1 30
  unless (QC.isSuccess res) $ do
    putStrLn (QC.output res)
    mapM_ (\CaseTrace {steps} -> mapM_ print steps) firstFailure
  let names = Set.fromList (concat [ ms | CaseSummary {moves = ms} <- cases ])
      played m = sum [ t | MoveCount {move = m', timesPlayed = t} <- moves, m' == m ]
  sequence
    [ check "the property passes" (QC.isSuccess res)
    , check "every case passed" (all (\CaseSummary {outcome} -> outcome == Passed) cases)
    , check ("a case lists its moves, not their steps: " <> show (Set.toList names)) (names `Set.isSubsetOf` Set.fromList ["orders.partner.send850", "orders.partner.replace850"] && not (Set.null names))
    , check ("the heavier move is drawn more: " <> show (played "send850", played "replace850")) (played "send850" > played "replace850" && played "replace850" > 0)
    , check "a draw's label is counted" (any (\LabelCount {label, cases = k} -> label == "rush" && k > 0) labels)
    ]

buggyPlatform :: IO [Bool]
buggyPlatform = do
  putStrLn "a platform that does not acknowledge a replacement:"
  pf <- newPlatform True True
  (res, RunTrace {narrowed, otherFailure = other}) <- run pf 1 30
  case narrowed of
    Nothing -> sequence [check "the property fails, with a narrowed case" False]
    Just CaseTrace {steps, replayable} -> do
      let ms = [ operation | StepRecord {kind = KindSettle, operation} <- steps ]
          failing = [ s | s@StepRecord {ok = False} <- steps ]
          failedChecks = [ (c, subj) | StepRecord {checks} <- failing, CheckRecord {check = c, held = False, subject = subj} <- checks ]
          outside = [ operation | StepRecord {inMove = Nothing, operation} <- steps ]
      sound <- newPlatform False True
      again <- replay pf (maybe [] pure replayable)
      fixed <- replay sound (maybe [] pure replayable)
      sequence
        [ check "the property fails" (not (QC.isSuccess res))
        , check "one fault alone: no try fails differently, and there is no other failure" (other == Nothing)
        , check ("the narrowed case is two whole moves: " <> show ms) (ms == ["send850", "replace850"])
        , check ("every step is in a move: " <> show outside) (null outside)
        , check ("it fails at replace850's settle step: " <> show [ operation | StepRecord {operation} <- failing ]) (map (\StepRecord {kind, operation} -> (kind, operation)) failing == [(KindSettle, "replace850")])
        , check ("the failure names the check and the order: " <> show failedChecks) (("stage", Just "orders #1") `elem` failedChecks)
        , check "the narrowed case replays to the same failure" (map (\ReplayRecord {replayOutcome, replayAt} -> (replayOutcome, replayAt)) again == [(ReplayFailed, Just (length steps))])
        , check "and passes once the platform is fixed" (map (\ReplayRecord {replayOutcome} -> replayOutcome) fixed == [ReplayPassed])
        ]

-- | zenbridge #2923: narrowing keeps the failure it started from. The
-- platform does not acknowledge a replacement (the first failure: the
-- @stage@ check, at replace850); and once that has happened it answers
-- every new order with a stray 999, so every narrowing try fails at its
-- first send850 on the check @no stray 999@, which the first failure did
-- not fail. QuickCheck alone takes the first
-- such try, and the narrowed case is then a single send850 that fails
-- another check than the one the run found. Here no such try is taken: the
-- narrowed case is the first failure's, the tries read failed and not
-- taken, and the first of them is kept in full as the run's other failure.
-- Each step of a kept case says what it allocated.
otherFault :: IO [Bool]
otherFault = do
  putStrLn "a narrowing try that fails another check than the first failure:"
  pf0 <- newPlatform True True
  let pf = pf0 {spreads = True}
  (res, RunTrace {firstFailure, narrowed, otherFailure, narrowing}) <- run pf 1 30
  let failedOf = maybe [] (\CaseTrace {steps} -> [ c | StepRecord {ok = False, checks} <- steps, CheckRecord {check = c, held = False} <- checks ])
      settlesOf = maybe [] (\CaseTrace {steps} -> [ operation | StepRecord {kind = KindSettle, operation} <- steps ])
      stepsOf' = maybe [] (\CaseTrace {steps} -> steps)
      differently = [ t | t@TrySummary {outcome = Failed, taken = False} <- narrowing ]
      takenTries = [ t | t@TrySummary {taken = True} <- narrowing ]
      allocations = [ a | StepRecord {allocated = a} <- stepsOf' firstFailure ]
  sequence
    [ check "the property fails" (not (QC.isSuccess res))
    , check ("the first failure fails the stage check: " <> show (failedOf firstFailure)) ("stage" `elem` failedOf firstFailure)
    , check ("there are tries that failed and were not taken: " <> show (length differently) <> " of " <> show (length narrowing)) (not (null differently))
    , check ("no try that failed another check was taken: " <> show (length takenTries) <> " taken") (null takenTries)
    , check ("the narrowed case still fails the stage check: " <> show (failedOf narrowed)) ("stage" `elem` failedOf narrowed)
    , check ("the narrowed case is the first failure's, a replacement among its moves: " <> show (settlesOf narrowed)) ("replace850" `elem` settlesOf narrowed && settlesOf narrowed == settlesOf firstFailure)
    , check ("the first try that failed differently is kept in full, as the other failure: " <> show (settlesOf otherFailure, failedOf otherFailure))
        (settlesOf otherFailure == ["send850"] && failedOf otherFailure == ["no stray 999"])
    , check "the other failure can be replayed: its case is kept" (maybe False (\CaseTrace {replayable} -> replayable /= Nothing) otherFailure)
    , check ("each step of the first failure says what it allocated: " <> show allocations) (not (null allocations) && all (maybe False (>= 0)) allocations && any (maybe False (> 0)) allocations)
    ]

unsettledPlatform :: IO [Bool]
unsettledPlatform = do
  putStrLn "a platform that never settles:"
  pf <- newPlatform False False
  (res, RunTrace {cases}) <- run pf 1 5
  let whys = [ w | CaseSummary {outcome = Inconclusive, why = Just w} <- cases ]
  sequence
    [ check "the property does not fail" (case res of QC.Failure {} -> False; _ -> True)
    , check "no case failed" (all (\CaseSummary {outcome} -> outcome /= Failed) cases)
    , check ("the cases that played a move are inconclusive, saying why: " <> show (take 1 whys)) (not (null whys) && all ("still busy" `isInfixOf`) (map T.unpack whys))
    ]

-- | A run's time limit cuts it while a move waits on the platform: the
-- cancel reaches the case (nothing on the way swallows it), and the case is
-- recorded as cut, at its last step, with the move it was in.
cutRun :: IO [Bool]
cutRun = do
  putStrLn "a run cut while a move waits on the platform:"
  pf0 <- newPlatform False True
  let pf = pf0 {stallAt = Just 2}
  rec <- newRecorderFor "toy" "orders" []
  r <- timeout 1000000 $ reify (model pf) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 30, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLTraced rec ps (runWebApis emptyApp) (scenario @s pf 1))
  closeCut rec "the run passed its time limit of 1 s"
  RunTrace {cases, cut} <- readRunTrace rec
  let lastCase = reverse cases
      cutSteps = maybe [] (\CaseTrace {steps} -> steps) cut
  sequence
    [ check "the time limit cut the run (the cancel was not swallowed)" (isNothing' r)
    , check "the last case is cut, saying why" (case lastCase of CaseSummary {outcome = Cut, why = Just w} : _ -> "time limit" `isInfixOf` T.unpack w; _ -> False)
    , check ("it is cut at its last step: " <> show (map (\CaseSummary {at} -> at) (take 1 lastCase), length cutSteps)) (case lastCase of CaseSummary {at = Just n} : _ -> n == length cutSteps && n > 0; _ -> False)
    , check ("its moves end with the one it was in: " <> show (map (\CaseSummary {moves = ms} -> ms) (take 1 lastCase))) (case lastCase of CaseSummary {moves = ms@(_ : _)} : _ -> last ms == "orders.partner.send850"; _ -> False)
    , check "the trace keeps the cut case's steps" (not (null cutSteps))
    ]
  where
    isNothing' = \case Nothing -> True; Just _ -> False

-- | Work that allocates: what a heavy 850 costs its sender.
heavyWork :: Int -> IO ()
-- not inlined: at a call with a constant the work would be floated out and done once for the whole program, and a
-- second measure of it would read nothing allocated
{-# NOINLINE heavyWork #-}
heavyWork k = void (evaluate (length (concatMap show [k .. k + 200000])))

-- | A move over its own budget is cut; a case over its budget is cut at a
-- later move although each of its moves is within the move's budget; and
-- light moves pass under the same budgets.
budgetRuns :: IO [Bool]
budgetRuns = do
  putStrLn "allocation budgets, a case's and a move's:"
  c0 <- getAllocationCounter
  heavyWork 0
  c1 <- getAllocationCounter
  let x = c0 - c1
  heavyPf <- newPlatform False True
  let hpf = heavyPf {heavy = True}
  (rMove, cutMove) <- budgetRun hpf AllocBudget {perCase = Nothing, perMove = Just (x `div` 2)}
  (rCase, cutCase) <- budgetRun hpf AllocBudget {perCase = Just (x * 3 `div` 2), perMove = Just (x * 3 `div` 2)}
  light <- newPlatform False True
  (rLight, _) <- budgetRun light AllocBudget {perCase = Just (x * 3 `div` 2), perMove = Just (x * 3 `div` 2)}
  let movesOf = maybe [] (\CaseTrace {steps} -> [ operation | StepRecord {kind = KindBegin, operation} <- steps ])
  sequence
    [ check ("a move over its budget is cut (" <> show (x `div` 1024) <> " KiB a heavy send, " <> show (x `div` 2048) <> " KiB a move)") (exceeded rMove && not (null (movesOf cutMove)))
    , check ("a case over its budget is cut at a later move: the moves begun " <> show (movesOf cutCase)) (exceeded rCase && length (movesOf cutCase) >= 2)
    , check "light moves pass under the same budgets" (either (const False) QC.isSuccess rLight)
    ]
  where
    exceeded = either (const True) (const False)

budgetRun :: Platform -> AllocBudget -> IO (Either AllocationLimitExceeded QC.Result, Maybe CaseTrace)
budgetRun pf b = do
  rec <- newRecorderFor "toy" "orders" []
  r <- try $ reify (model pf) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 20, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLTraced rec ps (\sess -> withCaseBudget b (runWebApis emptyApp sess)) (scenario @s pf 1))
  either (const (closeCut rec "the allocation budget")) (const (pure ())) r
  RunTrace {cut} <- readRunTrace rec
  pure (r, cut)

-- ---------------------------------------------------------------------------
-- The sink (zenbridge #2741)

-- | A sink that keeps what it is handed, in order.
collecting :: IO (TraceEvent -> IO (), IO [TraceEvent])
collecting = do
  ref <- newIORef []
  pure (\e -> modifyIORef' ref (e :), reverse <$> readIORef ref)

-- | The events as plays: each play's phase, its steps in the order handed
-- over, and its close; 'Left' when a step is out of place.
plays :: [TraceEvent] -> Either String [(Phase, [StepRecord], CaseClose)]
plays = go Nothing []
  where
    go open acc = \case
      [] -> case open of
        Nothing -> Right (reverse acc)
        Just (ph, _) -> Left ("a play is left open: " <> show ph)
      StepEnded ph st@StepRecord {n} : rest -> case open of
        Nothing | n == 1 -> go (Just (ph, [st])) acc rest
        Just (ph', sts) | ph' == ph && n == length sts + 1 -> go (Just (ph, sts ++ [st])) acc rest
        _ -> Left ("step " <> show n <> " of " <> show ph <> " is out of place")
      CaseEnded ph c : rest -> case open of
        Nothing -> go Nothing ((ph, [], c) : acc) rest
        Just (ph', sts) | ph' == ph -> go Nothing ((ph, sts, c) : acc) rest
        Just (ph', _) -> Left (show ph <> " closes while " <> show ph' <> " is open")

-- | What a recorder hands its sink: every step of every play once, in
-- order, as its checks left it; each play's close after its last step;
-- the narrowing tries and a replay by their phase; and each step as soon as
-- its checks have run, before the next step begins.
sinkRuns :: IO [Bool]
sinkRuns = do
  putStrLn "a recorder's sink, as the run plays:"
  -- a sound platform: every case passes
  (out, handedOver) <- collecting
  sound0 <- newPlatform False True
  -- what the sink had been handed last, each time a move's settle step began
  atSettles <- newIORef []
  let sound = sound0 {atSettle = handedOver >>= \es -> modifyIORef' atSettles (take 1 (reverse es) :)}
  (_, RunTrace {cases, discarded}) <- runTo (Just out) sound 1 30
  evs <- handedOver
  (_, RunTrace {cases = casesBare}) <- run sound0 1 30
  seen <- readIORef atSettles
  let ps = plays evs
      closes = [ c | Right xs <- [ps], (Generated _, _, c) <- xs ]
      passed = length [ () | CaseClose {outcome = Passed} <- closes ]
      dropped = length [ () | CaseClose {outcome = Discarded} <- closes ]
      settles' = [ st | StepEnded _ st@StepRecord {kind = KindSettle} <- evs ]
      amended StepRecord {checks, model = m} = not (null checks) && m /= Nothing
      line CaseSummary {outcome, moves = ms} = (outcome, ms)
      sendBeforeSettle = \case
        [StepEnded _ StepRecord {kind = KindGlue}] -> True
        _ -> False
  -- a buggy platform: a case fails, and is narrowed
  (outB, handedB) <- collecting
  buggy <- newPlatform True True
  (_, RunTrace {firstFailure, narrowed, narrowing}) <- runTo (Just outB) buggy 1 30
  evsB <- handedB
  let psB = either (const []) id (plays evsB)
      firstFailed = take 1 [ sts | (Generated _, sts, CaseClose {outcome = Failed}) <- psB ]
      tries = [ (k, sts, c) | (Narrowing k, sts, c) <- psB ]
      lastTaken = take 1 (reverse [ sts | (_, sts, CaseClose {outcome = Failed}) <- tries ])
      stepsOf = maybe [] (\CaseTrace {steps} -> steps)
  -- the narrowed case replayed
  (outR, handedR) <- collecting
  recR <- newRecorderTo outR "toy" "orders" []
  reify (model buggy) $ \(ps' :: Proxy s) ->
    replayCasesDL recR ps' (runWebApis emptyApp) (scenario @s buggy 1) (maybe [] pure (narrowed >>= \CaseTrace {replayable} -> replayable))
  evsR <- handedR
  sequence
    [ check ("every step comes once, in order, each play closed after its last step" <> either (": " <>) (const "") ps) (either (const False) (not . null) ps)
    , check ("a close per generated case: " <> show (passed, length cases)) (passed == length cases && passed > 0)
    , check ("a discarded case closes too: " <> show (dropped, discarded)) (dropped == discarded)
    , check "a step is handed over as its checks left it" (not (null settles') && all amended settles')
    , check ("a move's own step is handed over before its settle step begins: " <> show (length seen)) (not (null seen) && all sendBeforeSettle seen)
    , check "the trace is the same with a sink and without" (map line cases == map line casesBare)
    , check "the first failing case's steps are the trace's" (firstFailed == [stepsOf firstFailure] && not (null (stepsOf firstFailure)))
    , check ("the narrowing tries come as tries, one close each: " <> show (length tries, length narrowing)) (length tries == length narrowing && map (\(k, _, _) -> k) tries == [1 .. length tries] && not (null tries))
    , check "the last try that still failed is the narrowed case" (lastTaken == [stepsOf narrowed])
    , check "a replayed case comes as a replay, closed as it fared" (case plays evsR of
        Right [(Replayed 1, sts, CaseClose {outcome = Failed, at})] -> map shape sts == map shape (stepsOf narrowed) && at == Just (length sts) && not (null sts)
        _ -> False)
    ]
  where
    -- a replay's tokens are new: its steps are the narrowed case's by kind and operation
    shape StepRecord {kind, operation, ok} = (kind, operation, ok)

-- | A cut run: the steps the cut case had made reach the sink as the case
-- is closed, then its close, as cut.
sinkCut :: IO [Bool]
sinkCut = do
  putStrLn "a recorder's sink, a run cut:"
  pf0 <- newPlatform False True
  let pf = pf0 {stallAt = Just 2}
  (out, handedOver) <- collecting
  rec <- newRecorderTo out "toy" "orders" []
  _ <- timeout 1000000 $ reify (model pf) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 30, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLTraced rec ps (runWebApis emptyApp) (scenario @s pf 1))
  before <- handedOver
  closeCut rec "the run passed its time limit of 1 s"
  after <- handedOver
  RunTrace {cut} <- readRunTrace rec
  let cutSteps = maybe [] (\CaseTrace {steps} -> steps) cut
      lastPlay = either (const []) (take 1 . reverse) (plays after)
  sequence
    [ check "the cut case is open until it is closed" (either (const True) (const False) (plays before))
    , check ("its steps reach the sink, then its close, as cut: " <> show (length cutSteps)) (case lastPlay of
        [(_, sts, CaseClose {outcome = Cut, at, why = Just w})] -> sts == cutSteps && not (null sts) && at == Just (length sts) && "time limit" `isInfixOf` T.unpack w
        _ -> False)
    ]

-- ---------------------------------------------------------------------------
-- A move as its host is handed it (zenbridge #2715)

-- | An app of one route: it answers what its path names, echoed.
data EchoApp

type EchoR = EchoApp :// "echo" :/ Text

instance WebApi EchoApp where
  type Apis EchoApp = '[ Route '[GET] EchoR ]

instance ApiContract EchoApp GET EchoR where
  type ApiOut GET EchoR = Text
  type ApiErr GET EchoR = Text
  type OperationId GET EchoR = 'OpId EchoApp "echo"

data EchoImpl = EchoImpl

instance WebApiServer EchoImpl where
  type HandlerM EchoImpl = IO
  type ApiInterface EchoImpl = EchoApp

instance ApiHandler EchoImpl GET EchoR where
  handler _ req = respond ("echoed " <> pathParam req)

echoSessions :: WebApiSessionsConfig '[EchoApp]
echoSessions = addApp (serverAppTyped serverSettings EchoImpl) emptyApp

type EchoSt s = ApiState s () NoXState '[EchoApp]

-- | A glue step that gives the text.
glue :: Text -> Text -> DL (EchoSt s) (Val Text)
glue nm gives = fmap (Var id) $ action $ mkWebApiAction $
  EffectCall (T.unpack nm) (Just (info nm)) Set.empty (\_ -> pure (Right gives))

-- | A move that tracks nothing: only its steps matter here.
bare :: Text -> DL (EchoSt s) () -> DL (EchoSt s) ()
bare nm steps = move Move
  { name = nm, info = info nm, picked = [], makes = []
  , body = steps >> pure MoveBody {values = [], labels = Set.empty, uses = Set.empty}
  , tracks = M.empty, judge = noJudge, budget = 1 }

-- | A step before any move, then two moves: the first draws a fresh value,
-- calls the app with it and runs a glue step; the second runs one glue
-- step.
handedScenario :: DL (EchoSt s) ()
handedScenario = do
  void (freshM "outside")
  bare "first" $ do
    token <- freshM "po"
    void $ action $ successCall (ClientRequestVal
      {query = pure (), form = pure (), header = pure (), path = token, body = pure (), file = pure ()} :: ClientRequestVal GET EchoR)
    void (glue "stamp" "stamped")
  bare "second" (void (glue "seal" "sealed"))

-- | A step as the checks compare it: its kind, its operation, whether it
-- has a request, its value shown.
type StepShape = (StepKind, Text, Bool, String)

shapeOf :: MovePlayed -> (Text, [StepShape])
shapeOf MovePlayed {name, steps} =
  (name, [ (kind, operation, maybe False (const True) sent, show value) | MoveStep {kind, operation, sent, value} <- steps ])

-- | The scenario played once against a host that keeps the moves its
-- settle and its observe were handed, oldest first.
handedRun :: Bool -> IO (QC.Result, [MovePlayed], [MovePlayed])
handedRun traced = do
  toSettle <- newIORef []
  toObserve <- newIORef []
  let
    keeping = defMoveHost
      { settle = \mv _ -> liftIO (modifyIORef' toSettle (mv :)) >> pure (Right ())
      , observe = \mv _ -> liftIO (modifyIORef' toObserve (mv :)) >> pure (Right (SomeObservation ()))
      }
    echoModel :: WebApiGlobalStateModel () NoXState '[EchoApp]
    echoModel = WebApiGlobalStateModel
      { appAribitaryAction = \_ _ -> pure (Some (mkWebApiAction (ModelOnly "nothing" id)))
      , appInitState = ApiState
          { apiState = mempty, namedEntityTyped = mempty, defaultContext = Nothing, currentContext = Nothing
          , xActionState = initialState, generateFrom = Nothing, classTypes = mempty, prediction = emptyPrediction }
      , appStageOf = noStage
      , appRedraw = noRedraw
      , appMoveHost = keeping
      }
    args = QC.stdArgs {QC.maxSuccess = 1, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0)}
  rec <- newRecorderFor "toy" "handed" []
  res <- reify echoModel $ \(ps :: Proxy s) -> QC.quickCheckWithResult args $
    if traced
      then propDLTraced rec ps (runWebApis echoSessions) (handedScenario @s)
      else propDL ps (runWebApis echoSessions) (handedScenario @s)
  (,,) res <$> (reverse <$> readIORef toSettle) <*> (reverse <$> readIORef toObserve)

-- | What a move's host is handed: the move by its name, with its own
-- steps in the order they ran and nothing else; a call's request and its
-- answer, read back by their types; and the same to its settle and to its
-- observe, with a recorder listening or none.
handedMoves :: IO [Bool]
handedMoves = do
  putStrLn "a move's own steps, handed to its host:"
  (res, settled, observed) <- handedRun False
  (resT, settledT, observedT) <- handedRun True
  unless (QC.isSuccess res) (putStrLn (QC.output res))
  let
    shapes = map shapeOf settled
    firstSteps = concat (take 1 [ steps | MovePlayed {name = "first", steps} <- settled ])
    drawn = [ st | st@MoveStep {kind = KindFresh} <- firstSteps ]
    calls = [ st | st@MoveStep {kind = KindCall} <- firstSteps ]
    token = concat [ t | Just t <- map (fmap (: []) . answeredAs @Text) (take 1 drawn) ]
    sentPaths = [ p | Just ClientRequest {path = p} <- map (sentAs @GET @EchoR) calls ]
    answers = [ a | Just a <- map (answeredAs @Text) calls ]
  sequence
    [ check "the property passes, with a recorder and without" (QC.isSuccess res && QC.isSuccess resT)
    , check ("each move is handed to its settle by its name: " <> show (map fst shapes)) (map fst shapes == ["first", "second"])
    , check ("a move has its own steps in order, without its begin and settle or a step outside it: " <> show (map (\(k, op, _, _) -> (k, op)) (concatMap snd (take 1 shapes))))
        (map (map (\(k, op, s, _) -> (k, op, s)) . snd) (take 1 shapes) == [[(KindFresh, "fresh po", False), (KindCall, "EchoApp/echo", True), (KindGlue, "stamp", False)]])
    , check ("the second move has only its own: " <> show (map snd (drop 1 shapes))) (map snd (drop 1 shapes) == [[(KindGlue, "seal", False, show ("sealed" :: Text))]])
    , check ("a call's request is read back as it went out: " <> show sentPaths) (not (null token) && sentPaths == token)
    , check ("and its answer by its type: " <> show answers) (not (null token) && answers == map ("echoed " <>) token)
    , check "a value of another type is not read" (all (\st -> answeredAs @Int st == Nothing) firstSteps && all (\st -> maybe True (const False) (sentAs @POST @EchoR st)) calls)
    , check "its observe is handed the same move" (map shapeOf observed == shapes)
    , check "a recorder listening changes nothing of it" (map strip (map shapeOf settledT) == map strip shapes && map strip (map shapeOf observedT) == map strip shapes)
    ]
  where
    -- a play's tokens are its own: the moves compared by all but their values
    strip (nm, sts) = (nm, [ (k, op, s) | (k, op, s, _) <- sts ])

-- ---------------------------------------------------------------------------
-- The host's word after the checks, its evidence, a case's beginning
-- (zenbridge #2715)

-- | The host's word on a move once its checks have run. The host here
-- doubts every replacement. On a sound platform every check holds, so a
-- case that replaces an order is inconclusive, its settle step keeping
-- what its checks left. On the buggy platform the replacement's check
-- fails, so the case fails, and the host's reason stays with the failure.
-- The narrowed case, replayed where its checks hold, is inconclusive:
-- never passed.
hostWord :: IO [Bool]
hostWord = do
  putStrLn "a host's word after the checks:"
  let
    reason = "its directive never fired" :: Text
    doubting pf seen = (host pf)
      { verdict = \MovePlayed {name} _ cs -> do
          liftIO (modifyIORef' seen ((name, cs) :))
          pure (if name == "replace850" then MoveVerdict {inconclusive = Just reason, evidence = []} else noVerdict) }
    allHeld cs = not (null cs) && all (\CheckRecord {held} -> held) cs
  -- a sound platform
  sound <- newPlatform False True
  seenS <- newIORef []
  (out, handedOver) <- collecting
  (resS, RunTrace {cases = casesS}) <- runHost (doubting sound seenS) (Just out) sound 1 30
  evs <- handedOver
  handedS <- readIORef seenS
  let
    undecided = [ st | StepEnded (Generated _) st@StepRecord {inconclusive = Just _} <- evs ]
    asChecksLeft StepRecord {kind, operation, checks, model = m, ok, inconclusive} =
      kind == KindSettle && operation == "replace850" && allHeld checks && m /= Nothing && not ok && inconclusive == Just reason
    replaced CaseSummary {moves = ms} = "orders.partner.replace850" `elem` ms
  -- a platform that never settles: inconclusive before any check ran
  (outU, handedU) <- collecting
  busy <- newPlatform False False
  _ <- runTo (Just outU) busy 1 5
  evsU <- handedU
  let unsettled = [ checks | StepEnded _ StepRecord {inconclusive = Just _, checks} <- evsU ]
  -- the buggy platform
  buggy <- newPlatform True True
  seenB <- newIORef []
  (resB, RunTrace {narrowed}) <- runHost (doubting buggy seenB) Nothing buggy 1 30
  handedB <- readIORef seenB
  let
    failing = [ st | Just CaseTrace {steps} <- [narrowed], st@StepRecord {ok = False} <- steps ]
    kept = [ c | Just CaseTrace {replayable = Just c} <- [narrowed] ]
    failedStage = [ () | ("replace850", cs) <- handedB, CheckRecord {check = "stage", held = False} <- cs ]
  -- the narrowed case, replayed where its checks hold
  sound2 <- newPlatform False True
  seenR <- newIORef []
  again <- replayHost (doubting sound2 seenR) sound2 kept
  sequence
    [ check "the property does not fail" (case resS of QC.Failure {} -> False; _ -> True)
    , check ("a case that replaced an order is inconclusive, saying the host's reason: " <> show (length (filter replaced casesS)))
        (any replaced casesS && all (\c@CaseSummary {outcome, why} -> if replaced c then outcome == Inconclusive && why == Just reason else outcome == Passed) casesS)
    , check ("its settle step keeps what its checks left, and is marked: " <> show (length undecided)) (not (null undecided) && all asChecksLeft undecided)
    , check ("a move that did not settle has no check of its own: " <> show (length unsettled)) (not (null unsettled) && all null unsettled)
    , check "the host is handed every check's record" (not (null handedS) && all (allHeld . snd) handedS)
    , check "on the buggy platform the property fails" (not (QC.isSuccess resB) && case resB of QC.Failure {} -> True; _ -> False)
    , check ("the host saw the check that failed: " <> show (length failedStage)) (not (null failedStage))
    , check "the failing step is not inconclusive, and keeps the host's reason as evidence"
        (map (\StepRecord {kind, operation, inconclusive, evidence} -> (kind, operation, inconclusive, evidence)) failing
          == [(KindSettle, "replace850", Nothing, [Evidence {kind = "otherwise inconclusive", what = reason, detail = Nothing}])])
    , check "the failure's text names the reason" (("evidence, otherwise inconclusive: " <> T.unpack reason) `isInfixOf` QC.output resB)
    , check ("the narrowed case replayed where its checks hold is inconclusive, never passed: " <> show (map (\ReplayRecord {replayOutcome} -> replayOutcome) again))
        (map (\ReplayRecord {replayOutcome, replayWhy} -> (replayOutcome, replayWhy)) again == [(ReplayInconclusive, Just reason)])
    ]

-- | The evidence a host attaches to a move: on the move's settle step and
-- on no other, handed to a sink with the step; counted by kind over the
-- cases that counted, the first three in full; listed with a failure; and
-- bounded.
evidenceRuns :: IO [Bool]
evidenceRuns = do
  putStrLn "the evidence a host attaches to a move:"
  let
    noted nm = Evidence {kind = "noted", what = "seen after " <> nm, detail = Just (toJSON nm)}
    replacement = Evidence {kind = "replacement", what = "a replacement went out", detail = Nothing}
    of' nm = noted nm : [ replacement | nm == "replace850" ]
    noting pf = (host pf) {verdict = \MovePlayed {name} _ _ -> pure MoveVerdict {inconclusive = Nothing, evidence = of' name}}
    moveOf StepRecord {info = i, operation} = maybe operation (\StepInfo {trail} -> T.intercalate "." trail) i
  -- a sound platform: every case passes
  sound <- newPlatform False True
  (out, handedOver) <- collecting
  (res, RunTrace {evidence = counted}) <- runHost (noting sound) (Just out) sound 1 30
  evs <- handedOver
  let
    passedPlays = [ (k, sts) | Right ps <- [plays evs], (Generated k, sts, CaseClose {outcome = Passed}) <- ps ]
    carried = [ (kind, operation, evidence) | StepEnded _ StepRecord {kind, operation, evidence} <- evs ]
    seenOf kd = [ (k, st, e) | (k, sts) <- passedPlays, st@StepRecord {evidence} <- sts, e@Evidence {kind = kd'} <- evidence, kd' == kd ]
    expected kd = EvidenceCount
      { kind = kd
      , cases = Set.size (Set.fromList [ k | (k, _, _) <- seenOf kd ])
      , moves = length (seenOf kd)
      , first = take 3 [ EvidenceSeen {caseNumber = k, move = moveOf st, what, detail} | (k, st, Evidence {what, detail}) <- seenOf kd ] }
  -- the buggy platform: the failure lists the failing move's evidence
  buggy <- newPlatform True True
  (resB, RunTrace {firstFailure}) <- runHost (noting buggy) Nothing buggy 1 30
  let failing = [ evidence | Just CaseTrace {steps} <- [firstFailure], StepRecord {ok = False, evidence} <- steps ]
  -- a host that attaches too much
  let
    long = T.replicate 5000 "x"
    big = toJSON (T.replicate 40000 "y")
    flooding pf = (host pf)
      { verdict = \_ _ _ -> pure MoveVerdict {inconclusive = Nothing, evidence =
          Evidence {kind = "many", what = long, detail = Just big}
            : [ Evidence {kind = "many", what = T.pack (show k), detail = Just (toJSON k)} | k <- [2 .. 150 :: Int] ]} }
  flooded <- newPlatform False True
  (outF, handedF) <- collecting
  _ <- runHost (flooding flooded) (Just outF) flooded 1 5
  evsF <- handedF
  let keptF = concat (take 1 [ evidence | StepEnded _ StepRecord {kind = KindSettle, evidence} <- evsF ])
  -- a host that doubts every move: its cases count nothing
  doubted <- newPlatform False True
  (outD, handedD) <- collecting
  (_, RunTrace {evidence = countedD}) <- runHost ((noting doubted) {verdict = \MovePlayed {name} _ _ -> pure MoveVerdict {inconclusive = Just "never sure", evidence = of' name}}) (Just outD) doubted 1 5
  evsD <- handedD
  let carriedD = [ evidence | StepEnded _ StepRecord {kind = KindSettle, evidence} <- evsD ]
  sequence
    [ check "the property passes" (QC.isSuccess res)
    , check "a move's settle step carries its evidence, and no other step carries any"
        (not (null carried) && all (\(k, op, ev) -> if k == KindSettle then ev == of' op else null ev) carried)
    , check ("the run counts it by kind, over its cases and moves: " <> show (map (\EvidenceCount {kind, cases, moves} -> (kind, cases, moves)) counted))
        (counted == [expected "noted", expected "replacement"] && all (\EvidenceCount {cases, moves} -> cases > 0 && moves >= cases) counted)
    , check "with the first three of a kind in full: where each was seen, its line and its detail"
        (map (\EvidenceCount {first} -> length first) counted == [3, 3] && take 1 [ d | EvidenceCount {kind = "noted", first} <- counted, EvidenceSeen {detail = d} <- first ] == [Just (toJSON ("send850" :: Text))])
    , check "a failure's text lists the failing move's evidence" (not (QC.isSuccess resB) && "evidence, noted: seen after replace850" `isInfixOf` QC.output resB && "evidence, replacement: a replacement went out" `isInfixOf` QC.output resB)
    , check "and its step carries it" (failing == [of' "replace850"])
    , check ("a move keeps a hundred items and counts the rest: " <> show (length keptF))
        (length keptF == 101 && map (\Evidence {kind, what} -> (kind, what)) (drop 100 keptF) == [("evidence not kept", "50 more items (a move keeps 100)")])
    , check "an item's line is clipped" (take 1 [ T.length what | Evidence {what} <- keptF ] == [4001])
    , check "a detail over the limit is replaced by a note of its size, a small one kept"
        (map (\Evidence {detail} -> detail) (take 2 keptF) == [Just (object ["dropped" .= (40002 :: Int)]), Just (toJSON (2 :: Int))])
    , check ("an inconclusive case counts no evidence, though its step carries it: " <> show (length carriedD)) (null countedD && not (null carriedD) && all (not . null) carriedD)
    ]

-- | The host is told that a case begins: once for every play (a generated
-- case, a narrowing try, a regression case replayed), before its first
-- step.
caseBeginsRuns :: IO [Bool]
caseBeginsRuns = do
  putStrLn "a host told that a case begins:"
  let
    -- each telling noted with what the sink had been handed last
    telling pf told handedOver = (host pf) {caseBegins = liftIO (handedOver >>= \es -> modifyIORef' told (take 1 (reverse es) :))}
    betweenPlays = all (\case [] -> True; [CaseEnded {}] -> True; _ -> False)
    closes es = length [ () | CaseEnded {} <- es ]
  sound <- newPlatform False True
  toldS <- newIORef []
  (out, handedOver) <- collecting
  _ <- runHost (telling sound toldS handedOver) (Just out) sound 1 30
  evs <- handedOver
  beganS <- readIORef toldS
  buggy <- newPlatform True True
  toldB <- newIORef []
  (outB, handedB) <- collecting
  (_, RunTrace {narrowed, narrowing}) <- runHost (telling buggy toldB handedB) (Just outB) buggy 1 30
  evsB <- handedB
  beganB <- readIORef toldB
  toldR <- newIORef []
  (outR, handedR) <- collecting
  recR <- newRecorderTo outR "toy" "orders" []
  reify (modelOf (telling buggy toldR handedR)) $ \(ps :: Proxy s) ->
    replayCasesDL recR ps (runWebApis emptyApp) (scenario @s buggy 1) [ c | Just CaseTrace {replayable = Just c} <- [narrowed] ]
  beganR <- readIORef toldR
  sequence
    [ check ("once for every generated case: " <> show (length beganS, closes evs)) (length beganS == closes evs && not (null beganS))
    , check "before the case's first step" (betweenPlays beganS)
    , check ("and for every narrowing try: " <> show (length beganB, closes evsB, length narrowing)) (length beganB == closes evsB && not (null narrowing) && betweenPlays beganB)
    , check ("and for a regression case replayed: " <> show (length beganR)) (length beganR == 1)
    ]

-- | The host is told before every move what the case ran outside a move
-- since its last one (zenbridge #2919): a case's setup before its first
-- move, and nothing between two moves that follow each other.
beforeMoveRuns :: IO [Bool]
beforeMoveRuns = do
  putStrLn "a host told, before a move, what the case ran outside one:"
  pf <- newPlatform False True
  -- a case's begin (Nothing), then each telling: the move, the steps handed, and the begin steps recorded by then
  told <- newIORef []
  (out, handedOver) <- collecting
  let
    begun = (\es -> length [ () | StepEnded _ StepRecord {kind = KindBegin} <- es ]) <$> handedOver
    telling = (host pf)
      { caseBegins = liftIO (modifyIORef' told (Nothing :))
      , beforeMove = \MoveAhead {name, outside} -> liftIO $ do
          k <- begun
          modifyIORef' told (Just (name, [ (kind, operation) | MoveStep {kind, operation} <- outside ], k) :)
      }
    -- a setup of two steps outside a move, then the moves
    setUpThen :: forall s. DL (St s) ()
    setUpThen = do
      depot <- freshM "depot"
      _ <- sendStep pf "openDepot" pure depot
      scenario pf 1
    setUp = [(KindFresh, "fresh depot"), (KindGlue, "openDepot")]
    -- the tellings of each case, oldest first: a case's begin starts a group
    casesOf = foldr (\t acc -> case (t, acc) of
                       (Nothing, _) -> [] : acc
                       (Just x, c : cs) -> (x : c) : cs
                       (Just x, []) -> [[x]]) [[]]
  rec <- newRecorderTo out "toy" "orders" ["rush"]
  res <- reify (modelOf telling) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 30, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLTraced rec ps (runWebApis emptyApp) (setUpThen @s))
  evs <- handedOver
  tellings <- reverse <$> readIORef told
  let
    byCase = filter (not . null) (casesOf tellings)
    firsts = [ steps | (_, steps, _) : _ <- byCase ]
    laters = [ steps | _ : rest <- byCase, (_, steps, _) <- rest ]
    begins = length [ () | StepEnded _ StepRecord {kind = KindBegin} <- evs ]
    all' = [ x | Just x <- tellings ]
  sequence
    [ check "the property passes" (QC.isSuccess res)
    , check ("once for every move: " <> show (length all', begins)) (length all' == begins && begins > 0)
    , check "before the move's begin step" (and (zipWith (\(_, _, k) i -> k == i) all' [0 :: Int ..]))
    , check ("a case's first move is told the setup's steps, in the order they ran: " <> show (take 1 firsts)) (not (null firsts) && all (== setUp) firsts)
    , check ("and a move that follows another is told none: " <> show (length laters)) (not (null laters) && all null laters)
    , check "by the move's name" (all (\(nm, _, _) -> nm `elem` ["send850", "replace850"]) all')
    ]


-- ---------------------------------------------------------------------------
-- A case played one step at a time (zenbridge #2920): the step loop

-- | What a step's record says, without what differs from one play to the next (tokens, times, allocation).
recordShape :: StepRecord -> (Int, StepKind, Text, Bool, Maybe Int, [(Text, Bool, Maybe Text, Maybe Text, Maybe Text)], Bool)
recordShape StepRecord {n, kind, operation, ok, inMove, checks, inconclusive} =
  (n, kind, operation, ok, inMove, [ (c, h, sj, ex, ob) | CheckRecord {check = c, held = h, subject = sj, expected = ex, observed = ob} <- checks ], inconclusive /= Nothing)

-- | 'runTo' on the step loop: the cases drawn as 'runTo' draws them, each
-- played one step at a time, the call made before each of its moves.
runStepped :: (MoveNext -> IO ()) -> Maybe (TraceEvent -> IO ()) -> Platform -> Int -> IO (QC.Result, RunTrace)
runStepped ahead out pf n = do
  rec <- maybe newRecorderFor newRecorderTo out "toy" "orders" ["rush"]
  res <- reify (model pf) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = n, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLStepped rec ps (runWebApis emptyApp) ahead (scenario @s pf 1))
  (,) res <$> readRunTrace rec

-- | 'replay' on the step loop.
replayStepped :: (MoveNext -> IO ()) -> Platform -> [CaseRecord] -> IO [ReplayRecord]
replayStepped ahead pf cases = do
  rec <- newRecorderFor "toy" "orders" []
  reify (model pf) $ \(ps :: Proxy s) -> replayCasesStepped rec ps (runWebApis emptyApp) ahead (scenario @s pf 1) cases
  RunTrace {replays} <- readRunTrace rec
  pure replays

-- | Cases drawn from the program at a size (not played), the longest first.
drawnCases :: Int -> Int -> IO [CaseRecord]
drawnCases size howMany = do
  pf <- newPlatform False True
  reify (model pf) $ \(_ :: Proxy s) -> do
    let dl = unDynFormula (runDL initialAnnotatedState (scenario @s pf 1)) size
    ts <- QC.generate (QC.vectorOf howMany (generateDLTest dl size))
    pure (sortOn (\CaseRecord {items} -> negate (length items)) [ CaseRecord {format = caseFormat, scenario = "toy", property = "orders", size, items = caseItemsOf t} | t@(DLScript _) <- ts ])

-- | The walk an item at a time against the engine's whole walk. Tests
-- drawn from the program (not played): each one's items walked whole
-- ('replayTest') and one item at a time ('replayStepwise'), and every
-- prefix of its items too, as a case is cut short.
walkParity :: IO [Bool]
walkParity = do
  putStrLn "the replay walk one item at a time (zenbridge #2920):"
  pf <- newPlatform False True
  reify (model pf) $ \(_ :: Proxy s) -> do
    let dlAt n = unDynFormula (runDL initialAnnotatedState (scenario @s pf 1)) n
    drawn <- fmap concat $ forM [1 .. 30] $ \n -> map ((,) n) <$> QC.generate (QC.vectorOf 20 (QC.resize n (generateDLTest (dlAt n) n)))
    let scripts = [ (n, caseItemsOf t) | (n, t@(DLScript _)) <- drawn ]
        both n items = (replayTest webApiReplayHooks (dlAt n) items, replayStepwise webApiReplayHooks (dlAt n) items)
        -- both walks play the items and give the same test, and that test's items are the ones handed in. A refusal
        -- never counts: the engine's walk plays every prefix of a case the program plays (a case may end before
        -- its program does), so the walk an item at a time has to play each one too
        same n items = case both n items of
          (Right a, Right b) -> caseItemsOf a == caseItemsOf b && caseItemsOf a == items && show a == show b
          _ -> False
        whole = [ same n items | (n, items) <- scripts ]
        cuts = [ same n (take k items) | (n, items) <- scripts, k <- [0 .. length items] ]
        played = [ () | (n, items) <- scripts, (Right _, _) <- [both n items] ]
        -- a case the program no longer plays: its first move renamed
        renamed = [ (n, ItemPick p : ItemMove m {fqn = "gone"} : rest) | (n, ItemPick p : ItemMove m : rest) <- scripts ]
        refusals = [ (either Just (const Nothing) a, either Just (const Nothing) b) | (n, items) <- take 20 renamed, let (a, b) = both n items ]
    sequence
      [ check ("tests drawn from the program: " <> show (length scripts) <> " of " <> show (length drawn) <> ", " <> show (sum (map (length . snd) scripts)) <> " items, the longest " <> show (maximum (0 : map (length . snd) scripts))) (length scripts > 100)
      , check ("the whole walk replays every one of them: " <> show (length played)) (length played == length scripts)
      , check ("walked one item at a time, each gives the same test: " <> show (length (filter id whole)) <> " of " <> show (length whole)) (and whole)
      , check ("and so does every prefix of each (a case cut short), none refused by either walk: " <> show (length (filter id cuts)) <> " of " <> show (length cuts)) (and cuts)
      , check ("a case whose first move is gone is refused by both, for the same reason (" <> show (length refusals) <> " cases): " <> show (take 1 refusals)) (not (null refusals) && all (\(a, b) -> a /= Nothing && a == b) refusals)
      ]

-- | A regression case played by the engine's replay (the whole case
-- walked, then played by @runActions@) and on the step loop, each on a
-- platform of its own, made alike: they end alike, every step's record is
-- the same, the call is made before each move and no other, and at each
-- call the moves before it have reached the platform.
steppedCases :: IO [Bool]
steppedCases = do
  putStrLn "a regression case played on the step loop:"
  buggy <- newPlatform True True
  (_, RunTrace {narrowed}) <- run buggy 1 30
  let failing = [ c | Just CaseTrace {replayable = Just c} <- [narrowed] ]
  drawn0 <- drawnCases 30 60
  a <- concat <$> mapM (alike "the narrowed failing case, on the buggy platform" (newPlatform True True)) failing
  b <- concat <$> mapM (alike "the same case, on a sound platform" (newPlatform False True)) failing
  c <- concat <$> mapM (alike "a long case that passes" (newPlatform False True)) (take 1 drawn0)
  none <- check "there is a failing case and a long one to play" (not (null failing) && not (null drawn0))
  -- the same four held of every case drawn, on a sound platform and on the buggy one (where a case with a
  -- replacement fails, in both plays at the same step)
  let drawn = [ d | d@CaseRecord {items} <- drawn0, not (null [ () | ItemMove MoveRecord {kind = "begin"} <- items ]) ]
  onSound <- mapM (compared (newPlatform False True)) drawn
  onBuggy <- mapM (compared (newPlatform True True)) drawn
  let holds = filter (and . map snd . snd)
      failed = length . filter (\(passed, _) -> not passed)
  wide <- sequence
    [ check ("every case drawn, played both ways on a sound platform, the four hold: " <> show (length (holds onSound)) <> " of " <> show (length onSound) <> ", none failing") (length drawn > 20 && length (holds onSound) == length onSound && failed onSound == 0)
    , check ("and on the buggy platform: " <> show (length (holds onBuggy)) <> " of " <> show (length onBuggy) <> ", " <> show (failed onBuggy) <> " of them failing in both plays at the same step") (length (holds onBuggy) == length onBuggy && failed onBuggy > 0 && failed onBuggy < length onBuggy)
    ]
  -- a case the program no longer plays (its first move renamed): noted as such by both, for the same reason, and
  -- the loop calls for no move of it
  gone <- newPlatform False True
  callsG <- newIORef (0 :: Int)
  let renamed = take 1 [ k {items = ItemPick p : ItemMove m {fqn = "gone"} : rest} | k@CaseRecord {items = ItemPick p : ItemMove m : rest} <- drawn ]
      said rs = [ (replayOutcome, replayWhy, length replaySteps) | ReplayRecord {replayOutcome, replayWhy, replaySteps} <- rs ]
  wholeG <- replay gone renamed
  steppedG <- replayStepped (\_ -> modifyIORef' callsG (+ 1)) gone renamed
  madeG <- readIORef callsG
  cant <- check ("a case the program no longer plays is noted as such by both, and nothing of it plays: " <> show (said steppedG))
    (not (null renamed) && said steppedG == said wholeG && map (\(o, _, k) -> (o, k)) (said steppedG) == [(CantReplay, 0)] && madeG == 0)
  pure (none : a ++ b ++ c ++ wide ++ [cant])
  where
    alike :: String -> IO Platform -> CaseRecord -> IO [Bool]
    alike label mk c@CaseRecord {items} = do
      (_, held) <- compared mk c
      putStrLn ("  " <> label <> " (" <> show (length items) <> " items, " <> show (length [ () | ItemMove MoveRecord {kind = "begin"} <- items ]) <> " moves):")
      mapM (uncurry check) held
    -- a case played by the engine's replay and on the step loop: whether it passed, and the four things held of it
    compared :: IO Platform -> CaseRecord -> IO (Bool, [(String, Bool)])
    compared mk c@CaseRecord {items} = do
      pfA <- mk
      engine <- replay pfA [c]
      pfB@Platform {docs} <- mk
      pauses <- newIORef []
      stepped <- replayStepped (\MoveNext {phase, name} -> readIORef docs >>= \ds -> threadDelay 2000 >> modifyIORef' pauses ((phase, name, length ds) :)) pfB [c]
      seen <- reverse <$> readIORef pauses
      let begins = [ (n, fqn) | ItemMove MoveRecord {n, kind = "begin", fqn} <- items ]
          docsSeen = map (\(_, _, d) -> d) seen
          ended = [ (replayOutcome, replayAt) | ReplayRecord {replayOutcome, replayAt} <- stepped ]
          engineEnded = [ (replayOutcome, replayAt) | ReplayRecord {replayOutcome, replayAt} <- engine ]
          played = concat [ replaySteps | ReplayRecord {replaySteps} <- stepped ]
          engineSteps = concat [ replaySteps | ReplayRecord {replaySteps} <- engine ]
          failedAt = case ended of
            [(_, at)] -> at
            _ -> Nothing
          -- the calls due: one before every move of the case, up to the step it failed at and none after
          due = maybe begins (\k -> filter ((<= k) . fst) begins) failedAt
          -- the documents due at each: every move before a call has settled, so it left its 850 and the 855 that
          -- answers it (the buggy platform's unanswered replacement fails its case there: no call comes after it)
          docsDue = take (length due) [0, 2 ..] :: [Int]
      pure ( map fst ended == [ReplayPassed]
           , [ ("  both plays end alike: " <> show ended, ended == engineEnded && length ended == 1)
             , ("  every step's record is the same: " <> show (length played) <> " steps", map recordShape played == map recordShape engineSteps && not (null played))
             , ("  the call is made before each move and no other, in its play and by its name: " <> show (length seen) <> " calls", [ (ph, nm) | (ph, nm, _) <- seen ] == [ (Replayed 1, nm) | (_, nm) <- due ] && not (null due))
             , ("  and at each the platform holds exactly what the moves before it left (its documents): " <> show docsSeen, docsSeen == docsDue)
             ] )

-- | A property's cases drawn and played on the step loop: the run a call
-- that returns at once gives is the run that plays each case whole; a
-- case that fails is not narrowed; the call is made once before every
-- move, with every earlier step already handed to the sink; one that
-- never returns is cut as a settle is; and what it allocates is charged to
-- no budget.
steppedRuns :: IO [Bool]
steppedRuns = do
  putStrLn "a property's cases drawn and played on the step loop:"
  -- a call that returns at once, against the run that plays each case whole
  (outN, handedN) <- collecting
  plain <- newPlatform False True
  (_, RunTrace {cases = casesN}) <- runTo (Just outN) plain 1 30
  evsN <- handedN
  (outP, handedP) <- collecting
  sound <- newPlatform False True
  (resP, RunTrace {cases = casesP}) <- runStepped (\_ -> pure ()) (Just outP) sound 30
  evsP <- handedP
  -- a buggy platform: the run that plays each case whole narrows its failing case, the stepped one does not
  wholeB <- newPlatform True True
  (_, RunTrace {cases = casesW, firstFailure = firstW, narrowing = triesW}) <- run wholeB 1 30
  (outB, handedB) <- collecting
  buggy <- newPlatform True True
  callsB <- newIORef []
  (resB, RunTrace {cases = casesB, narrowing = triesB, narrowed = narrowedB, firstFailure = firstB}) <-
    runStepped (\ahead -> handedB >>= \es -> modifyIORef' callsB ((ahead, length es) :)) (Just outB) buggy 30
  evsB <- handedB
  calls <- reverse <$> readIORef callsB
  let begins = [ (k, ph, operation) | (k, StepEnded ph StepRecord {kind = KindBegin, operation}) <- zip [0 :: Int ..] evsB ]
      called = [ (k, ph, nm) | (MoveNext {phase = ph, name = nm}, k) <- calls ]
      itemsOf t = [ its | Just CaseTrace {replayable = Just CaseRecord {items = its}} <- [t] ]
      playedB = concat (itemsOf firstB)
      drawnW = concat (itemsOf firstW)
      endsSettled its = case reverse its of
        ItemMove MoveRecord {kind = "settle"} : _ -> True
        _ -> False
      stepsOf = maybe [] (\CaseTrace {steps} -> map recordShape steps)
      triesSeen = [ () | StepEnded (Narrowing _) _ <- evsB ] ++ [ () | CaseEnded (Narrowing _) _ <- evsB ]
  -- a call that never returns: the first made after a move of its case, cut from outside
  stuck <- newPlatform False True
  (outC, handedC) <- collecting
  never <- newEmptyMVar
  let afterAMove = \case
        StepEnded _ StepRecord {kind = KindSettle} : _ -> True
        _ -> False
  recC <- newRecorderTo outC "toy" "orders" []
  rC <- timeout 1000000 $ reify (model stuck) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 30, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLStepped recC ps (runWebApis emptyApp) (\_ -> handedC >>= \es -> when (afterAMove (reverse es)) (takeMVar never)) (scenario @s stuck 1))
  closeCut recC "its person stopped it"
  RunTrace {cases = casesC, cut = cutC} <- readRunTrace recC
  let cutSteps = maybe [] (\CaseTrace {steps} -> steps) cutC
      cutBegins = [ () | StepRecord {kind = KindBegin} <- cutSteps ]
      cutSettles = [ () | StepRecord {kind = KindSettle} <- cutSteps ]
  -- a call that allocates more than a move may: light moves, the same budgets
  c0 <- getAllocationCounter
  heavyWork 0
  c1 <- getAllocationCounter
  let x = c0 - c1
  light <- newPlatform False True
  recA <- newRecorderFor "toy" "orders" []
  rA <- try $ reify (model light) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 20, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLStepped recA ps (\sess -> withCaseBudget AllocBudget {perCase = Just (x * 3 `div` 2), perMove = Just (x * 3 `div` 2)} (runWebApis emptyApp sess)) (\_ -> heavyWork 0 >> heavyWork 1) (scenario @s light 1))
  sequence
    [ check "a call that returns at once: the property passes" (QC.isSuccess resP)
    , check ("and the run is the one that plays each case whole: its cases, " <> show (length casesP)) (map line casesP == map line casesN && not (null casesN))
    , check ("and every event handed to the sink: " <> show (length evsP, length evsN)) (map event evsP == map event evsN)
    , check ("on the buggy platform it fails at the case the whole run fails at, the cases before it the same: case " <> show (length casesB)) (not (QC.isSuccess resB) && map line casesB == map line casesW && not (null casesB))
    -- the case as played: what the whole run drew, as far as the move it failed in (a whole run keeps the case as drawn, the moves after the failure too)
    , check ("its failing case is the one the whole run drew as far as it was played (" <> show (length playedB) <> " of " <> show (length drawnW) <> " items, ending at a move's settle), with every step's record the same")
        (not (null playedB) && playedB == take (length playedB) drawnW && endsSettled playedB && stepsOf firstB == stepsOf firstW && not (null (stepsOf firstB)))
    , check ("nothing is narrowed (the whole run made " <> show (length triesW) <> " tries): no try, no event of one, and the run's finding is the failing case as it was played")
        (null triesB && null triesSeen && not (null triesW) && narrowedB == firstB && narrowedB /= Nothing)
    , check ("the call is made once before every move: " <> show (length called, length begins)) (map (\(_, ph, nm) -> (ph, nm)) called == map (\(_, ph, op) -> (ph, op)) begins && not (null begins))
    , check "with every step before the move handed to the sink, and none of the move" (map (\(k, _, _) -> k) called == map (\(k, _, _) -> k) begins)
    , check "each in a drawn case" (all (\(_, ph, _) -> case ph of { Generated _ -> True; _ -> False }) called)
    , check "a call that never returns is cut (the cancel reaches it)" (case rC of Nothing -> True; Just _ -> False)
    , check "the case it held is closed as cut, saying why" (case reverse casesC of CaseSummary {outcome = Cut, why = Just w} : _ -> w == "its person stopped it"; _ -> False)
    , check ("at the last step of the move before, nothing of the move it held: " <> show (length cutBegins, length cutSettles, length cutSteps))
        (not (null cutBegins) && length cutBegins == length cutSettles && case reverse cutSteps of StepRecord {kind = KindSettle} : _ -> True; _ -> False)
    , check ("what a call allocates is charged to no budget (" <> show (2 * x `div` 1024) <> " KiB a call, " <> show (x * 3 `div` 2048) <> " KiB a move)") (either (\(_ :: AllocationLimitExceeded) -> False) QC.isSuccess rA)
    ]
  where
    line CaseSummary {outcome, moves = ms} = (outcome, ms)
    -- a run's tokens are its own: an event by its play and its recordShape
    event = \case
      StepEnded ph StepRecord {n, kind, operation, ok, inMove} -> (ph, Just (n, kind, operation, ok, inMove), Nothing)
      CaseEnded ph CaseClose {outcome, at, moves = ms} -> (ph, Nothing, Just (outcome, at, ms))

-- ---------------------------------------------------------------------------
-- A play decided a move at a time (zenbridge #2920): the chooser

-- | 'send850', with a quantity its steps draw by a quantifier that says
-- where it was written. 0 to 9 is what the draw produces; the quantifier's
-- own test takes any number, as a kept case may hold one the draw no
-- longer makes.
send850q :: Platform -> DL (St s) ()
send850q pf = move Move
  { name = "send850", info = info "send850", picked = [], makes = [("orders", "850 arrives")]
  , body = do
      token <- freshM "po"
      qty <- forAllWritten ["orders", "partner", "send850", "qty"] (object ["min" .= (0 :: Int), "max" .= (9 :: Int)]) (\q -> q >= 0 && q <= 9) (QC.choose (0, 9 :: Int)) (const True) (const [])
      rush <- genValM (QC.arbitrary :: QC.Gen Bool) QC.shrink
      pv <- sendStep pf "send850" (receiveNew pf) token
      pure MoveBody {values = [SomeVal pv], labels = Set.fromList ([ "rush" | rush ] ++ [ "big" | qty > 5 ]), uses = Set.empty}
  , tracks = M.singleton "orders" orders, judge, budget = 1 }

scenarioQ :: Platform -> DL (St s) ()
scenarioQ pf = anyMoves 6 [(3, send850q pf), (1, replace850 pf)]

trailOf :: Text -> [Text]
trailOf nm = ["orders", "partner", nm]

-- | What a pause showed, as plain data: the move it is before, the case's
-- own next move, each move the program allows with how many ways it may
-- begin and the things its pick chose among, and whether the case may end.
data Seen = Seen
  { at :: Int
  , own :: Maybe Text
  , offered :: [(Text, Int, [Value])]
  , ends :: Bool
  , before :: Int
  , follows :: Bool
  }
  deriving (Eq, Show)

pauseSeen :: Pause s () NoXState '[] -> Seen
pauseSeen Pause {number, following, ahead, ways, mayEnd, soFar} = Seen
  { at = number
  , own = (\pl -> let PlannedMove {name} = plannedMove pl in name) <$> ahead
  , offered = [ (name, length alternatives, nub [ from | alt <- alternatives, WayPick {placed = Just PickPlace {place = "thing" : _, from}} <- alt ]) | MoveWay {name, alternatives} <- ways ]
  , ends = mayEnd
  , before = length soFar
  , follows = following
  }

-- | What a test answers at a pause: the case's own next move, the end of
-- the case, or a move of its choosing (its name, which of its ways, the
-- values held, the attempt).
data Ask = AskOwn | AskEnd | AskMove Text (Maybe Int) [Hold] Int

-- | A pause answered from a script, each pause noted; a script that has
-- run out ends the case.
asking :: IORef [Ask] -> IORef [Seen] -> Pause s () NoXState '[] -> IO (Decision (St s))
asking script seen p@Pause {plan} = do
  modifyIORef' seen (pauseSeen p :)
  next <- atomicModifyIORef' script (\case { [] -> ([], AskEnd); a : rest -> (rest, a) })
  case next of
    AskOwn -> pure PlayAhead
    AskEnd -> pure EndCase
    AskMove nm alt hs att -> case plan Choice {move = Just (trailOf nm), alternative = alt, holds = hs, attempt = att} of
      Right pl -> pure (Play pl)
      Left why -> fail ("the test's own choice was refused: " <> T.unpack why)

-- | A known case (none: nobody drew one) played on the step loop against
-- the platform, each pause decided by the test: how the play is noted, and
-- the case as it stood before each move played.
chosenPlay :: Platform -> Int -> [CaseItem] -> (forall s. Pause s () NoXState '[] -> IO (Decision (St s))) -> IO ([ReplayRecord], [[CaseItem]])
chosenPlay pf sd items decideIt = do
  rec <- newRecorderFor "toy" "orders" []
  told <- newIORef []
  reify (model pf) $ \(ps :: Proxy s) ->
    replayCasesChosen rec ps (runWebApis emptyApp) Stepper {seed = sd, decide = decideIt, playing = \_ _ its -> modifyIORef' told (its :)} (scenarioQ @s pf)
      [CaseRecord {format = caseFormat, scenario = "toy", property = "orders", size = 30, items}]
  RunTrace {replays} <- readRunTrace rec
  (,) replays . reverse <$> readIORef told

-- | 'chosenPlay' by a script.
scripted :: Platform -> [CaseItem] -> [Ask] -> IO ([ReplayRecord], [[CaseItem]], [Seen])
scripted pf items asks = do
  script <- newIORef asks
  seen <- newIORef []
  (replays, told) <- chosenPlay pf 11 items (asking script seen)
  (,,) replays told . reverse <$> readIORef seen

-- | Cases the engine's whole replay plays against a platform, of the
-- chooser's scenario.
replayQ :: Platform -> [[CaseItem]] -> IO [ReplayRecord]
replayQ pf cases = do
  rec <- newRecorderFor "toy" "orders" []
  reify (model pf) $ \(ps :: Proxy s) -> replayCasesDL rec ps (runWebApis emptyApp) (scenarioQ @s pf)
    [ CaseRecord {format = caseFormat, scenario = "toy", property = "orders", size = 30, items} | items <- cases ]
  RunTrace {replays} <- readRunTrace rec
  pure replays

-- | A property of the chooser's scenario run once on the step loop, each
-- pause decided by the test: QuickCheck's word, the run's trace, and the
-- case as it stood before each move played.
chosenRun :: Platform -> (forall s. Pause s () NoXState '[] -> IO (Decision (St s))) -> IO (QC.Result, RunTrace, [[CaseItem]])
chosenRun pf decideIt = do
  rec <- newRecorderFor "toy" "orders" []
  told <- newIORef []
  res <- reify (model pf) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 1, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 1}
      (propDLChosen rec ps (runWebApis emptyApp) Stepper {seed = 11, decide = decideIt, playing = \_ _ its -> modifyIORef' told (its :)} (scenarioQ @s pf))
  trace <- readRunTrace rec
  (,,) res trace . reverse <$> readIORef told

settledIn :: [CaseItem] -> [Text]
settledIn its = [ fqn | ItemMove MoveRecord {kind = "settle", fqn} <- its ]

picksOf :: [CaseItem] -> [(Maybe [Text], Value)]
picksOf its = [ (written, value) | ItemPick PickRecord {written, value} <- its ]

chosenPlays :: IO [Bool]
chosenPlays = do
  putStrLn "a play decided a move at a time (zenbridge #2920, the chooser):"
  -- nobody draws the case: two orders, the second replaced, and the end
  sound <- newPlatform False True
  (playedS, toldS, seenS) <- scripted sound [] [AskMove "send850" Nothing [] 0, AskMove "send850" Nothing [] 0, AskMove "replace850" (Just 1) [] 0, AskEnd]
  let lastS = case reverse toldS of { c : _ -> c; [] -> [] }
  again <- newPlatform False True
  replayedS <- replayQ again [lastS]
  walked <- reify (model sound) $ \(_ :: Proxy s) ->
    pure (either Left (\t -> Right (caseItemsOf t == lastS)) (replayTest webApiReplayHooks (unDynFormula (runDL initialAnnotatedState (scenarioQ @s sound)) 30) lastS))
  -- on the buggy platform the replacement is not acknowledged
  buggy <- newPlatform True True
  (playedB, toldB, _) <- scripted buggy [] [AskMove "send850" Nothing [] 0, AskMove "replace850" (Just 0) [] 0, AskMove "send850" Nothing [] 0]
  let lastB = case reverse toldB of { c : _ -> c; [] -> [] }
  bugAgain <- newPlatform True True
  replayedB <- replayQ bugAgain [lastB]
  fixed <- newPlatform False True
  replayedF <- replayQ fixed [lastB]
  -- a person's values: worked out at the first pause, none of it played until one is chosen
  probe <- newPlatform False True
  found <- newIORef []
  let probing :: forall s. Pause s () NoXState '[] -> IO (Decision (St s))
      probing Pause {number, plan} = case number of
        1 -> do
          let ask hs att = plan Choice {move = Just (trailOf "send850"), alternative = Nothing, holds = hs, attempt = att}
              shown = fmap (\pl -> let PlannedMove {values} = plannedMove pl in [ (index, value, (\PickPlace {place} -> place) <$> placed, redrawn) | ValueShown {index, pick = PickRecord {value}, placed, redrawn} <- values ])
              itemsIn = fmap (\pl -> let PlannedMove {moveItems} = plannedMove pl in moveItems)
              labelsAfter = fmap (\pl -> let PlannedMove {modelAfter = ApiState {prediction}} = plannedMove pl in [ Set.toList labels | Thing {labels} <- predictedThings prediction ])
              freshOf = fmap (\pl -> let PlannedMove {freshValues} = plannedMove pl in freshValues)
              drawnFrom = fmap (\pl -> let PlannedMove {values} = plannedMove pl in [ from | ValueShown {placed = Just PickPlace {from}} <- values ])
              qtyPlace = Just (trailOf "send850" ++ ["qty"])
              held7 = ask [Hold {index = 1, value = toJSON (7 :: Int), must = True}, Hold {index = 2, value = toJSON True, must = True}] 0
              held2 = ask [Hold {index = 1, value = toJSON (2 :: Int), must = True}, Hold {index = 2, value = toJSON False, must = True}] 0
              outside = ask [Hold {index = 1, value = toJSON (99 :: Int), must = True}] 0
              soft = ask [Hold {index = 1, value = toJSON (99 :: Int), must = False}] 0
              mistyped = ask [Hold {index = 1, value = toJSON ("seven" :: Text), must = True}] 0
              noOrder = plan Choice {move = Just (trailOf "replace850"), alternative = Nothing, holds = [], attempt = 0}
              attempts = [ itemsIn (ask [] a) | a <- [0 .. 19 :: Int] ]
              leftOf = either Just (const Nothing)
          let said what ok = (what, ok) :: (String, Bool)
          writeIORef found
            [ ("a move worked out twice at one pause, with the same attempt, is the same move", itemsIn (ask [] 0) == itemsIn (ask [] 0) && either (const False) (not . null) (itemsIn (ask [] 0)))
            , ("another attempt draws again: " <> show (length (nub attempts)) <> " different moves in 20 attempts", length (nub attempts) > 1 && all (either (const False) (const True)) attempts)
            , said ("each value is shown by its place among the move's draws and the rule that drew it: " <> show (shown (ask [] 0)))
                (case shown (ask [] 0) of { Right [(1, _, pl, False), (2, _, Nothing, False)] -> pl == qtyPlace; _ -> False })
            , said ("with what it is drawn from, as the scenario says it: " <> show (drawnFrom (ask [] 0))) (drawnFrom (ask [] 0) == Right [object ["min" .= (0 :: Int), "max" .= (9 :: Int)]])
            , said ("the fresh value it will make is named, not made: " <> show (freshOf (ask [] 0))) (freshOf (ask [] 0) == Right ["po"])
            , said ("values held are the move's values: " <> show (shown held7)) (shown held7 == Right [(1, toJSON (7 :: Int), qtyPlace, False), (2, toJSON True, Nothing, False)])
            , said ("and they feed the prediction as drawn ones do (what the order is predicted to carry): " <> show (labelsAfter held7, labelsAfter held2)) (labelsAfter held7 == Right [["big", "rush"]] && labelsAfter held2 == Right [[]])
            , said ("a value its draw could not have produced is refused, naming the draw: " <> show (leftOf outside)) (maybe False (\why -> "qty" `T.isInfixOf` why && "could have produced" `T.isInfixOf` why) (leftOf outside))
            , said ("so is a value of another type: " <> show (leftOf mistyped)) (leftOf mistyped /= Nothing)
            , said ("held without insisting, it is drawn again and the move says so: " <> show (shown soft))
                (case shown soft of { Right ((1, v, _, True) : _) -> v `elem` map (toJSON :: Int -> Value) [0 .. 9]; _ -> False })
            , said ("a move the program does not allow here is refused (no order to replace): " <> show (leftOf noOrder)) (leftOf noOrder /= Nothing)
            ]
          either (fail . T.unpack) (pure . Play) held7
        2 -> do
          -- an order stands acknowledged: both moves are allowed, by the weights the scenario gives them (3 to 1)
          let names = [ nm | a <- [0 .. 199 :: Int], Right pl <- [plan Choice {move = Nothing, alternative = Nothing, holds = [], attempt = a}], let PlannedMove {name = nm} = plannedMove pl ]
              sends = length (filter (== "send850") names)
              replaces = length (filter (== "replace850") names)
          modifyIORef' found (++ [ ("a move nobody names is drawn by the scenario's weights (3 to 1): " <> show sends <> " new orders, " <> show replaces <> " replacements in 200 attempts", sends + replaces == 200 && replaces >= 20 && sends > 2 * replaces) ])
          pure EndCase
        _ -> pure EndCase
  (playedP, toldP) <- chosenPlay probe 11 [] probing
  probes <- readIORef found
  let lastP = case reverse toldP of { c : _ -> c; [] -> [] }
      -- the case as kept, its quantity changed by hand to one the draw no longer makes
      stale = [ case it of { ItemPick PickRecord {pickType, written = Just w} | w == trailOf "send850" ++ ["qty"] -> ItemPick PickRecord {pickType, value = toJSON (50 :: Int), written = Just w}; _ -> it } | it <- lastP ]
  keptAgain <- newPlatform False True
  replayedP <- replayQ keptAgain [lastP, stale]
  -- a known case left part-way: its first move played as it has it, the second the test's own, and the end
  known <- newPlatform False True
  drawn <- reify (model known) $ \(_ :: Proxy s) -> do
    let dl = unDynFormula (runDL initialAnnotatedState (scenarioQ @s known)) 30
    ts <- QC.generate (QC.vectorOf 60 (generateDLTest dl 30))
    pure [ its | t@(DLScript _) <- ts, let its = caseItemsOf t, length (settledIn its) >= 3 ]
  let kept = case drawn of { c : _ -> c; [] -> [] }
  (playedK, toldK, seenK) <- scripted known kept [AskOwn, AskMove "send850" Nothing [Hold {index = 1, value = toJSON (3 :: Int), must = True}] 0, AskEnd]
  -- a known case played to its last move, and one move more
  longer <- newPlatform False True
  let two = takeMoves 2 kept
  (playedL, toldL, seenL) <- scripted longer two [AskOwn, AskOwn, AskMove "send850" Nothing [] 0, AskOwn]
  -- a property's own run: the case closed in the run's record as it was played
  runB <- newPlatform True True
  scriptB <- newIORef [AskMove "send850" Nothing [] 0, AskMove "replace850" (Just 0) [] 0]
  seenRB <- newIORef []
  (resB, RunTrace {cases = casesB, firstFailure = firstB, narrowed = narrowedB, narrowing = triesB}, toldRB) <- chosenRun runB (asking scriptB seenRB)
  runS <- newPlatform False True
  scriptS <- newIORef [AskMove "send850" Nothing [] 0, AskMove "send850" Nothing [] 0, AskEnd]
  seenRS <- newIORef []
  (resS, RunTrace {cases = casesS}, toldRS) <- chosenRun runS (asking scriptS seenRS)
  let keptOf t = [ its | Just CaseTrace {replayable = Just CaseRecord {items = its}} <- [t] ]
      outcomes rs = [ (replayOutcome, replayAt) | ReplayRecord {replayOutcome, replayAt} <- rs ]
      stepsIn rs = concat [ map recordShape replaySteps | ReplayRecord {replaySteps} <- rs ]
      failedAtB = [ (kind, operation) | ReplayRecord {replaySteps} <- playedB, StepRecord {ok = False, kind, operation} <- replaySteps ]
  a <- sequence
    [ check ("nobody drew the case: at the first pause the program allows a new order and no replacement, and the case may end: " <> show (take 1 seenS))
        (case seenS of { Seen {at = 1, own = Nothing, offered = [("send850", 1, [])], ends = True, before = 0} : _ -> True; _ -> False })
    , check ("with two orders acknowledged, a replacement may begin two ways, one for each order its pick chose among: " <> show (take 1 (drop 2 seenS)))
        (case drop 2 seenS of { Seen {at = 3, offered = [("send850", 1, []), ("replace850", 2, [amongst])]} : _ -> amongst == object ["track" .= ("orders" :: Text), "stage" .= ("855 sent" :: Text), "things" .= [1, 2 :: Int]]; _ -> False })
    , check ("three chosen moves and the end pass: " <> show (outcomes playedS)) (outcomes playedS == [(ReplayPassed, Nothing)] && length seenS == 4)
    , check ("the play said its case before each move, the move in it: " <> show (map settledIn toldS)) (map settledIn toldS == [["send850"], ["send850", "send850"], ["send850", "send850", "replace850"]])
    , check ("the case as played is one the engine's whole walk plays, item for item: " <> show walked) (walked == Right True)
    , check "kept as a regression case, it replays as passed with every step's record the same" (outcomes replayedS == [(ReplayPassed, Nothing)] && stepsIn replayedS == stepsIn playedS && not (null (stepsIn playedS)))
    , check ("on the buggy platform the chosen case fails at the replacement's settle step, and the move after it never plays: " <> show failedAtB)
        (failedAtB == [(KindSettle, "replace850")] && map settledIn toldB == [["send850"], ["send850", "replace850"]])
    , check "kept as played, it replays to the same failure at the same step, and passes once the platform is fixed"
        (outcomes replayedB == outcomes playedB && map fst (outcomes playedB) == [ReplayFailed] && stepsIn replayedB == stepsIn playedB && map fst (outcomes replayedF) == [ReplayPassed])
    ]
  b <- mapM (uncurry check) probes
  c <- sequence
    [ check ("a person's values at the first pause: " <> show (length probes) <> " things held of them") (length probes == 12)
    , check ("the move played with the values held: its case keeps the quantity by the rule that drew it: " <> show (picksOf lastP)) ((Just (trailOf "send850" ++ ["qty"]), toJSON (7 :: Int)) `elem` picksOf lastP && map fst (outcomes playedP) == [ReplayPassed])
    , check ("that case replays, and so does one that keeps a quantity the draw no longer makes (the check is on a choice only): " <> show (outcomes replayedP)) (map fst (outcomes replayedP) == [ReplayPassed, ReplayPassed])
    , check ("a known case of " <> show (length (settledIn kept)) <> " moves is offered move by move, its own next move first: " <> show [ (at, own) | Seen {at, own} <- seenK ])
        (length (settledIn kept) >= 3 && [ (at, own) | Seen {at, own} <- take 2 seenK ] == zip [1, 2] (map Just (take 2 (settledIn kept))))
    , check ("left at its second move, the play follows no case from there: " <> show (map settledIn toldK, [ own | Seen {own} <- drop 2 seenK ]))
        (map settledIn toldK == [take 1 (settledIn kept), take 1 (settledIn kept) ++ ["send850"]] && [ (own, follows) | Seen {own, follows} <- seenK ] == [(Just "send850", True), (Just (settledIn kept !! 1), True), (Nothing, False)] && map fst (outcomes playedK) == [ReplayPassed])
    , check "what it played of the known case is the known case's, item for item, and the chosen move follows it"
        (case toldK of { [one, both] -> one == take (length one) kept && take (length one) both == one && (Just (trailOf "send850" ++ ["qty"]), toJSON (3 :: Int)) `elem` picksOf (drop (length one) both); _ -> False })
    , check ("a known case played to its last move has none of its own left, and a move chosen there plays on: " <> show ([ own | Seen {own} <- seenL ], map settledIn toldL))
        ([ (own, follows) | Seen {own, follows} <- seenL ] == map (\m -> (Just m, True)) (settledIn two) ++ [(Nothing, True), (Nothing, False)] && map (length . settledIn) toldL == [1, 2, 3] && map fst (outcomes playedL) == [ReplayPassed])
    , check ("a property run on the loop and decided by the test fails where the chosen case does: " <> show (length casesB) <> " case") (not (QC.isSuccess resB) && length casesB == 1 && null triesB)
    , check "its record keeps the case as it was played (not the case the property drew), and that is the run's finding"
        (keptOf firstB == take 1 (reverse toldRB) && not (null toldRB) && keptOf narrowedB == keptOf firstB && map settledIn (keptOf firstB) == [["send850", "replace850"]])
    , check ("on a sound platform two chosen moves and the end close the case passed, its moves the chosen ones: " <> show [ moves | CaseSummary {moves} <- casesS ])
        (QC.isSuccess resS && [ (moves, outcome) | CaseSummary {moves, outcome} <- casesS ] == [(["orders.partner.send850", "orders.partner.send850"], Passed)] && map settledIn toldRS == [["send850"], ["send850", "send850"]])
    ]
  pure (a ++ b ++ c)
  where
    -- a case's first moves, each from the picks before its begin step to its settle step
    takeMoves :: Int -> [CaseItem] -> [CaseItem]
    takeMoves k its = go k its
      where
        go 0 _ = []
        go _ [] = []
        go j (it : rest) = case it of
          ItemMove MoveRecord {kind = "settle"} -> it : go (j - 1) rest
          _ -> it : go j rest

-- ---------------------------------------------------------------------------
-- What a check's record says of its thing (zenbridge #2918, #2721)

-- | A check about a thing names it as its track does, beside the engine's
-- own name for it; a stage check carries the stage predicted and the
-- stage observed, when they agree and when they do not; a track that
-- names nothing leaves the name out.
namedChecks :: IO [Bool]
namedChecks = do
  putStrLn "a check's record, the thing by its name and the stages compared:"
  buggy <- newPlatform True True
  (_, RunTrace {narrowed}) <- run buggy 1 30
  let steps' = maybe [] (\CaseTrace {steps} -> steps) narrowed
      settles' = [ checks | StepRecord {kind = KindSettle, checks} <- steps' ]
      stageOfMove cs = [ (held, subject, name, expected, observed) | CheckRecord {check = "stage", held, subject, name, expected, observed} <- cs ]
      pos = [ p | (_, _, Just p, _, _) <- concatMap stageOfMove settles' ]
      others = [ (subject, name, expected, observed) | cs <- settles', CheckRecord {check = c, subject, name, expected, observed} <- cs, c /= "stage" ]
  -- the same scenario, its track naming nothing
  (outU, handedU) <- collecting
  sound <- newPlatform False True
  recU <- newRecorderTo outU "toy" "orders" []
  _ <- reify (model sound) $ \(ps :: Proxy s) ->
    QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 5, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
      (propDLTraced recU ps (runWebApis emptyApp) (anyMoves 6 [(1, unnamed850 @s sound)]))
  evsU <- handedU
  let unnamed = [ (subject, name) | StepEnded _ StepRecord {kind = KindSettle, checks} <- evsU, CheckRecord {check = "stage", subject, name} <- checks ]
  sequence
    [ check ("the narrowed case is two moves: " <> show (length settles')) (length settles' == 2)
    , check ("a stage check that held carries both stages, the same: " <> show (take 1 (map stageOfMove settles')))
        (case map stageOfMove settles' of
           [(True, Just "orders #1", Just _, Just "855 sent", Just "855 sent")] : _ -> True
           _ -> False)
    , check ("one that did not carries the stage predicted and the stage observed: " <> show (drop 1 (map stageOfMove settles')))
        (case drop 1 (map stageOfMove settles') of
           [[(False, Just "orders #1", Just _, Just "855 sent", Just "850 arrives")]] -> True
           _ -> False)
    , check ("the thing is named as its track names it, the same on each move: " <> show pos) (length pos == 2 && all ("PO " `T.isPrefixOf`) pos && length (Set.fromList pos) == 1)
    , check ("another check about the thing carries its name and compares nothing: " <> show (take 1 others))
        (not (null others) && all (\(subj, nm, e, o) -> e == Nothing && o == Nothing && (subj == Nothing) == (nm == Nothing)) others && any (\(_, nm, _, _) -> nm /= Nothing) others)
    , check ("a track that names nothing: the engine's own name alone: " <> show (take 1 unnamed)) (not (null unnamed) && all (\(subj, nm) -> subj /= Nothing && nm == Nothing) unnamed)
    ]

-- | 'send850', judged by a property whose track names nothing.
unnamed850 :: forall s. Platform -> DL (St s) ()
unnamed850 = judged850 (noNames judge)
  where
    noNames :: Judge -> Judge
    noNames Judge {asks, stageOf, atStage, afterMove, always, stageReads, checkReads} =
      Judge {asks, stageOf, nameOf = M.empty, atStage, afterMove, always, stageReads, checkReads}

-- | 'send850', judged by the judge given.
judged850 :: forall s. Judge -> Platform -> DL (St s) ()
judged850 j pf = move Move
  { name = "send850", info = info "send850", picked = [], makes = [("orders", "850 arrives")]
  , body = do
      token <- freshM "po"
      pv <- sendStep pf "send850" (receiveNew pf) token
      pure MoveBody {values = [SomeVal pv], labels = Set.empty, uses = Set.empty}
  , tracks = M.singleton "orders" orders, judge = j, budget = 1 }

-- | zenbridge #2757: a judge says what it needs read, and the host's
-- observing step is handed that.
--
-- The scenario's judge asks for the documents of the case's own orders, by
-- their POs. The platform keeps every case's documents, as a real one
-- does. So at each move the host is handed the POs of that case alone, it
-- answers with their documents, and what the checks read does not grow
-- with what the platform holds. The ask is made after the move ran: an
-- order the move itself made is in it.
--
-- A judge that cannot say what it needs (a value it could not work out, or
-- an exception) leaves the move inconclusive, saying why: the host is not
-- asked and no check runs, as when nothing can be observed.
--
-- A check's record says what the check was judged from: a stage check its
-- track's reads; a check about a thing its track's and its own, each once;
-- a check across things its own.
askedReads :: IO [Bool]
askedReads = do
  putStrLn "what a judge asks, handed to the host's observing step:"
  pf@Platform {docs} <- newPlatform False True
  handed <- newIORef []
  let
    h0@MoveHost {observe = answer} = host pf
    keeping = h0
      { observe = \mv@MovePlayed {name} ask -> do
          r <- answer mv ask
          liftIO $ do
            held <- length <$> readIORef docs
            let asked = case ask of SomeAsk a -> cast a :: Maybe Asked
                answered = case r of
                  Right (SomeObservation o) -> length <$> (cast o :: Maybe [Doc])
                  Left _ -> Nothing
            modifyIORef' handed ((name, asked, answered, held) :)
          pure r }
  (out, handedOver) <- collecting
  (res, RunTrace {cases}) <- runHost keeping (Just out) pf 1 30
  evs <- handedOver
  seen <- reverse <$> readIORef handed
  let
    asked' = [ a | (_, Just a, _, _) <- seen ]
    sizes = [ Set.size pos | Asked {pos} <- asked' ]
    -- a making move's ask names the order it made: as many POs as the case has things, the made one among them
    madeInAsk = [ Set.size touched == 1 | ("send850", Just Asked {touched}, _, _) <- seen ]
    answeredAndHeld = [ (n, held) | (_, _, Just n, held) <- seen ]
    lastHeld = if null answeredAndHeld then 0 else snd (last answeredAndHeld)
    readsOf nm = nub [ restsOn | StepEnded (Generated _) StepRecord {kind = KindSettle, checks} <- evs, CheckRecord {check = c, restsOn} <- checks, c == nm ]
    -- the most orders one case made: its making moves
    mostMade = maximum (0 : [ length (filter (== "orders.partner.send850") ms) | CaseSummary {moves = ms} <- cases ])
  -- a judge that cannot say what it needs: by a reason, and by an exception
  let
    refusing :: (LookUp -> Judged -> Either Text Asked) -> Judge
    refusing why = case judge of
      Judge {stageOf, nameOf, atStage, afterMove, always, stageReads, checkReads} ->
        Judge {asks = why, stageOf, nameOf, atStage, afterMove, always, stageReads, checkReads}
    cannot :: LookUp -> Judged -> Either Text Asked
    cannot _ _ = Left "an order's PO is not known"
    throws :: LookUp -> Judged -> Either Text Asked
    throws _ _ = error "the ask could not be worked out"
    unasked j = do
      p <- newPlatform False True
      observed <- newIORef (0 :: Int)
      let h1@MoveHost {observe = answer1} = host p
          counting = h1 {observe = \mv ask -> liftIO (modifyIORef' observed (+ 1)) >> answer1 mv ask}
      (outU, handedU) <- collecting
      recU <- newRecorderTo outU "toy" "orders" []
      r <- reify (modelOf counting) $ \(ps :: Proxy s) ->
        QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 5, QC.chatty = False, QC.replay = Just (mkQCGen 7, 0), QC.maxDiscardRatio = 3}
          (propDLTraced recU ps (runWebApis emptyApp) (anyMoves 6 [(1, judged850 @s j p)]))
      RunTrace {cases = cs} <- readRunTrace recU
      evsU <- handedU
      n <- readIORef observed
      pure
        ( r
        , [ w | CaseSummary {outcome = Inconclusive, why = Just w} <- cs ]
        , [ () | CaseSummary {outcome = Failed} <- cs ]
        , [ checks | StepEnded _ StepRecord {kind = KindSettle, checks} <- evsU ]
        , n )
  (resC, whysC, failedC, checksC, observedC) <- unasked (refusing cannot)
  (resT, whysT, failedT, checksT, observedT) <- unasked (refusing throws)
  sequence
    [ check "the property passes" (QC.isSuccess res)
    , check "every case passed" (all (\CaseSummary {outcome} -> outcome == Passed) cases)
    , check ("every move's observing step was handed the judge's ask: " <> show (length asked') <> " of " <> show (length seen)) (not (null seen) && length asked' == length seen)
    , check ("an ask names the case's own orders, never more than one case made: " <> show (if null sizes then 0 else maximum sizes) <> " of " <> show mostMade)
        (not (null sizes) && minimum sizes == 1 && maximum sizes == mostMade)
    , check ("the ask is made after the move ran: the order a move made is in it: " <> show (length madeInAsk)) (not (null madeInAsk) && and madeInAsk)
    , check ("the host answers with the asked orders' documents, not all the platform holds: at most " <> show (if null answeredAndHeld then 0 else maximum (map fst answeredAndHeld)) <> " of " <> show lastHeld)
        (not (null answeredAndHeld) && all (\(n, held) -> n <= held) answeredAndHeld && maximum (map fst answeredAndHeld) * 4 < lastHeld)
    , check ("a stage check's record says its track's reads: " <> show (readsOf "stage")) (readsOf "stage" == [["sent", "acknowledged"]])
    , check ("a check about a thing: its track's reads and its own, each once: " <> show (readsOf "one-855-per-850")) (readsOf "one-855-per-850" == [["sent", "acknowledged"]])
    , check ("a check across things: its own: " <> show (readsOf "an 850 per move", readsOf "no stray 999")) (readsOf "an 850 per move" == [["sent"]] && readsOf "no stray 999" == [["strays"]])
    , check "a judge that cannot say what it needs: the property does not fail" (case resC of QC.Failure {} -> False; _ -> True)
    , check ("its moves are inconclusive, saying why: " <> show (take 1 whysC))
        (not (null whysC) && null failedC && all (== "nothing could be observed: what the checks read could not be asked: an order's PO is not known") whysC)
    , check ("the host is not asked, and no check runs: " <> show observedC) (observedC == 0 && not (null checksC) && all null checksC)
    , check "a judge whose ask throws: the property does not fail" (case resT of QC.Failure {} -> False; _ -> True)
    , check ("its moves are inconclusive, the exception as the reason: " <> show (take 1 whysT))
        (not (null whysT) && null failedT && all (\w -> "what the checks read could not be asked: " `T.isInfixOf` w && "the ask could not be worked out" `T.isInfixOf` w) whysT)
    , check ("the host is not asked then either: " <> show observedT) (observedT == 0 && all null checksT)
    ]
