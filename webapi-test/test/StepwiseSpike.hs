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
-- an acknowledged order and sends its replacement. The host observes the
-- platform's documents; the track's @stageOf@ reads an order's stage off
-- them, and a check at @855 sent@ holds one 855 per 850 the moves sent.
--
-- One section has an app of its own, one route that echoes its path
-- (zenbridge #2715): a move's own steps, as its host is handed them, with
-- a call among them. Then the host's word on a move once its checks have
-- run, the evidence it attaches to a move, and its being told that a case
-- begins. The last is a recorder that waits before each move (zenbridge
-- #2721), and what a check's record says of the thing it is about: its
-- name as its track gives it (zenbridge #2918) and the two stages a stage
-- check compared.
module Main (main) where

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.MVar (newEmptyMVar, takeMVar)
import           Control.Exception (AllocationLimitExceeded (..), evaluate, try)
import           Control.Monad (unless, void, when)
import           System.Mem (getAllocationCounter)
import           Test.WebApi.Budget
import           Control.Monad.IO.Class (liftIO)
import           Data.Aeson (object, toJSON, (.=))
import           Data.IORef
import           Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Typeable (Proxy (..), gcast)
import           System.Exit (exitFailure)
import qualified Test.QuickCheck as QC
import           System.Timeout (timeout)
import           Test.QuickCheck.DynamicLogic (DL, action)
import           Test.QuickCheck.Random (mkQCGen)
import           Test.QuickCheck.StateModel (Any (..), HasVariables (..), LookUp, initialState)
import           Test.WebApi (ClientRequest (..), WebApiSessionsConfig, addApp, emptyApp, runWebApis)
import           Test.WebApi.Case (CaseItem (..), CaseRecord (..), MoveRecord (..), caseFormat)
import           Test.WebApi.Replay (caseItemsOf, replayTest, webApiReplayHooks)
import           Test.WebApi.Stepwise
import           Test.QuickCheck.DynamicLogic (runDL)
import           Test.QuickCheck.DynamicLogic.Internal (DynFormula (..), DynLogicTest (..), generateDLTest)
import           Test.QuickCheck.StateModel (initialAnnotatedState)
import           Control.Monad (forM)
import           Data.List (findIndex, sort, sortOn)
import           Data.Word (Word64)
import           Test.WebApi.DynamicLogic
import           Test.WebApi.Moves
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

host :: Platform -> MoveHost '[]
host Platform {docs, settles, atSettle} = defMoveHost
  { settle = \_ _ -> liftIO atSettle >> pure (if settles then Right () else Left "the platform is still busy")
  , observe = \_ -> liftIO (Right . SomeObservation <$> readIORef docs)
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
  { stageOf = M.singleton "orders" $ StageOf $ \lkp ds t -> do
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

-- | Work that allocates: what a heavy 850 costs its sender.
heavyWork :: Int -> IO ()
heavyWork k = void (evaluate (length (concatMap show [k .. k + 200000])))

-- ---------------------------------------------------------------------------
-- SPIKE, zenbridge #2920: the replay walk one item at a time, a case played one step at a time, a case chosen a
-- move at a time, and what listing the moves costs. Against the toy platform above.

main :: IO ()
main = do
  results <- sequence [walkParity, knownCases, chosenCases, listingCost]
  unless (and (concat results)) exitFailure

-- | What a step's record says, without what differs from one play to the next (tokens, times, allocation).
shape :: StepRecord -> (Int, StepKind, Text, Bool, Maybe Int, [(Text, Bool, Maybe Text, Maybe Text, Maybe Text)], Bool)
shape StepRecord {n, kind, operation, ok, inMove, checks, inconclusive} =
  (n, kind, operation, ok, inMove, [ (c, h, sj, ex, ob) | CheckRecord {check = c, held = h, subject = sj, expected = ex, observed = ob} <- checks ], inconclusive /= Nothing)

-- | Question 1. Tests drawn from the program (not played): each one's items walked whole ('replayTest') and one
-- item at a time ('replayStepwise'), and every prefix of its items too, as narrowing cuts a case.
walkParity :: IO [Bool]
walkParity = do
  putStrLn "question 1, the replay walk one item at a time:"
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

-- | Questions 2 and 3. A known case played by the engine's replay (the whole case walked, then played by
-- @runActions@) and by the spike's loop (an item walked, its step played by @runSteps@, then the next item),
-- each on a platform of its own, made alike.
knownCases :: IO [Bool]
knownCases = do
  putStrLn "questions 2 and 3, a known case played one step at a time:"
  buggy <- newPlatform True True
  (_, RunTrace {narrowed}) <- run buggy 1 30
  let failing = [ c | Just CaseTrace {replayable = Just c} <- [narrowed] ]
  sound0 <- newPlatform False True
  long <- reify (model sound0) $ \(_ :: Proxy s) -> do
    let dl = unDynFormula (runDL initialAnnotatedState (scenario @s sound0 1)) 30
    ts <- QC.generate (QC.vectorOf 60 (generateDLTest dl 30))
    pure (sortOn (\CaseRecord {items} -> negate (length items)) [ CaseRecord {format = caseFormat, scenario = "toy", property = "orders", size = 30, items = caseItemsOf t} | t@(DLScript _) <- ts ])
  a <- concat <$> mapM (alike "the narrowed failing case, on the buggy platform" (newPlatform True True)) failing
  b <- concat <$> mapM (alike "the same case, on a sound platform" (newPlatform False True)) failing
  c <- concat <$> mapM (alike "a long case that passes" (newPlatform False True)) (take 1 long)
  none <- check "there is a failing case and a long one to play" (not (null failing) && not (null long))
  -- the same four held of every case drawn, on a sound platform and on the buggy one (where a case with a
  -- replacement fails, in both plays at the same step)
  let drawn = [ d | d@CaseRecord {items} <- long, not (null [ () | ItemMove MoveRecord {kind = "begin"} <- items ]) ]
  onSound <- mapM (compared (newPlatform False True)) drawn
  onBuggy <- mapM (compared (newPlatform True True)) drawn
  let holds = filter (and . map snd . snd)
      failed = length . filter (\(passed, _) -> not passed)
  wide <- sequence
    [ check ("every case drawn, played both ways on a sound platform, the four hold: " <> show (length (holds onSound)) <> " of " <> show (length onSound) <> ", none failing") (length drawn > 20 && length (holds onSound) == length onSound && failed onSound == 0)
    , check ("and on the buggy platform: " <> show (length (holds onBuggy)) <> " of " <> show (length onBuggy) <> ", " <> show (failed onBuggy) <> " of them failing in both plays at the same step") (length (holds onBuggy) == length onBuggy && failed onBuggy > 0 && failed onBuggy < length onBuggy)
    ]
  pure (none : a ++ b ++ c ++ wide)
  where
    alike :: String -> IO Platform -> CaseRecord -> IO [Bool]
    alike label mk c@CaseRecord {items} = do
      (_, held) <- compared mk c
      putStrLn ("  " <> label <> " (" <> show (length items) <> " items, " <> show (length [ () | ItemMove MoveRecord {kind = "begin"} <- items ]) <> " moves):")
      mapM (uncurry check) held
    -- a case played by the engine's replay and by the spike's loop: whether it passed, and the four things held of it
    compared :: IO Platform -> CaseRecord -> IO (Bool, [(String, Bool)])
    compared mk c@CaseRecord {size, items} = do
      pfA <- mk
      engine <- replay pfA [c]
      pfB@Platform {docs} <- mk
      rec <- newRecorderFor "toy" "orders" []
      pauses <- newIORef []
      res <- reify (model pfB) $ \(ps :: Proxy s) -> do
        let dl = unDynFormula (runDL initialAnnotatedState (scenario @s pfB 1)) size
        beginReplay rec 1
        QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 1, QC.maxShrinks = 0, QC.maxDiscardRatio = 1, QC.chatty = False}
          (propStepwiseCase ps (Just rec) (runWebApis emptyApp) dl (\n nm -> readIORef docs >>= \ds -> threadDelay 2000 >> modifyIORef' pauses ((n, nm, length ds) :)) items)
      played <- takeSteps rec
      seen <- reverse <$> readIORef pauses
      let begins = [ (n, fqn) | ItemMove MoveRecord {n, kind = "begin", fqn} <- items ]
          docsSeen = map (\(_, _, d) -> d) seen
          failedAt = fst (stepsFailure played)
          ended = (if QC.isSuccess res then ReplayPassed else ReplayFailed, failedAt)
          engineEnded = [ (replayOutcome, replayAt) | ReplayRecord {replayOutcome, replayAt} <- engine ]
          engineSteps = concat [ replaySteps | ReplayRecord {replaySteps} <- engine ]
          -- the pauses due: one before every move of the case, up to the step it failed at and none after
          due = maybe begins (\k -> filter ((<= k) . fst) begins) failedAt
          -- the documents due at each: every move before a pause has settled, so it left its 850 and the 855 that
          -- answers it (the buggy platform's unanswered replacement fails its case there: no pause comes after it)
          docsDue = take (length due) [0, 2 ..] :: [Int]
      pure ( QC.isSuccess res
           , [ ("  both plays end alike: " <> show ended, engineEnded == [ended])
             , ("  every step's record is the same: " <> show (length played) <> " steps", map shape played == map shape engineSteps && not (null played))
             , ("  the pause is called before each move and no other, by its number and name: " <> show (map (\(n, _, _) -> n) seen), map (\(n, nm, _) -> (n, nm)) seen == due && not (null due))
             , ("  and at each the platform holds exactly what the moves before it left (its documents): " <> show docsSeen, docsSeen == docsDue)
             ] )

-- | A case chosen a move at a time against the platform: at each pause the script's next move is looked for among
-- what the program allows. What each pause listed, how long each listing took (ns), QuickCheck's result, the
-- steps' records, the case as played, and what of the script was not found.
chosen :: Platform -> [Text] -> IO ([[Option]], [Word64], QC.Result, [StepRecord], Maybe CaseRecord, Either Text (), [Text])
chosen pf script = do
  rec <- newRecorderFor "toy" "orders" []
  left <- newIORef script
  listed <- newIORef []
  took <- newIORef []
  missing <- newIORef []
  (res, kept, again) <- reify (model pf) $ \(ps :: Proxy s) -> do
    let dl = unDynFormula (runDL initialAnnotatedState (scenario @s pf 1)) 30
        chooser ns opts = do
          modifyIORef' listed (opts :)
          modifyIORef' took (ns :)
          readIORef left >>= \case
            [] -> pure Nothing
            w : rest -> do
              writeIORef left rest
              case findIndex (\Option {what} -> what == w) opts of
                Nothing -> modifyIORef' missing (w :) >> pure Nothing
                found -> pure found
    out <- newIORef Nothing
    beginReplay rec 1
    res <- QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 1, QC.maxShrinks = 0, QC.maxDiscardRatio = 1, QC.chatty = False}
      (propStepwiseChosen ps (Just rec) (runWebApis emptyApp) dl chooser out)
    t <- readIORef out
    let items = maybe [] caseItemsOf t
        -- the case as played, through the engine's own walk: is it a case the program plays, and the same one?
        again = case replayTest webApiReplayHooks dl items of
          Left why -> Left why
          Right t' -> if caseItemsOf t' == items then Right () else Left "the walk gives another case"
    pure (res, fmap (const CaseRecord {format = caseFormat, scenario = "toy", property = "orders", size = 30, items}) t, again)
  played <- takeSteps rec
  (,,,,,,) <$> (reverse <$> readIORef listed) <*> (reverse <$> readIORef took) <*> pure res <*> pure played <*> pure kept <*> pure again <*> (reverse <$> readIORef missing)

-- | Stage 2's own play: nobody draws the case. On the buggy platform, the two moves of the run's narrowed case are
-- chosen one after the other; on a sound one, six moves.
chosenCases :: IO [Bool]
chosenCases = do
  putStrLn "a case chosen a move at a time (stage 2's play):"
  -- what a run of the buggy platform narrows to, for comparison
  ran <- newPlatform True True
  (_, RunTrace {narrowed}) <- run ran 1 30
  let narrowedMoves = [ fqn | Just CaseTrace {replayable = Just CaseRecord {items}} <- [narrowed], ItemMove MoveRecord {kind = "settle", fqn} <- items ]
  buggy <- newPlatform True True
  (listedB, _, resB, playedB, keptB, againB, missingB) <- chosen buggy ["begin send850", "begin replace850"]
  let whats = map (map (\Option {what} -> what))
      failingB = [ (kind, operation) | StepRecord {ok = False, kind, operation} <- playedB ]
      keptMoves = [ fqn | Just CaseRecord {items} <- [keptB], ItemMove MoveRecord {kind = "settle", fqn} <- items ]
  bugAgain <- newPlatform True True
  replayedB <- replay bugAgain (maybe [] pure keptB)
  fixed <- newPlatform False True
  replayedF <- replay fixed (maybe [] pure keptB)
  sound <- newPlatform False True
  let scriptS = ["begin send850", "begin send850", "begin replace850", "begin send850", "begin replace850", "begin replace850"]
  (listedS, _, resS, playedS, keptS, againS, missingS) <- chosen sound scriptS
  soundAgain <- newPlatform False True
  replayedS <- replay soundAgain (maybe [] pure keptS)
  sequence
    [ check ("at the first pause the program allows a stop and send850, and no replacement (no order to replace): " <> show (take 1 (whats listedB)))
        (case whats listedB of first : _ -> "stop" `elem` first && "begin send850" `elem` first && "begin replace850" `notElem` first; _ -> False)
    , check ("after an order, a replacement too: " <> show (take 1 (drop 1 listedB))) (case whats listedB of _ : second : _ -> "begin replace850" `elem` second; _ -> False)
    , check ("every move of the script was among what its pause listed: " <> show missingB) (null missingB)
    , check ("on the buggy platform the chosen case fails at replace850's settle step: " <> show failingB) (not (QC.isSuccess resB) && failingB == [(KindSettle, "replace850")])
    , check ("the case as played is one the engine's walk plays, item for item: " <> show againB) (againB == Right ())
    , check ("its moves are the run's narrowed case's: " <> show (keptMoves, narrowedMoves)) (keptMoves == narrowedMoves && not (null keptMoves))
    , check "kept as a regression case, it replays to the same failure at the same step" ([ (replayOutcome, replayAt) | ReplayRecord {replayOutcome, replayAt} <- replayedB ] == [(ReplayFailed, Just (length playedB))])
    , check "with every step's record the same" (concat [ map shape replaySteps | ReplayRecord {replaySteps} <- replayedB ] == map shape playedB && not (null playedB))
    , check "and passes once the platform is fixed" ([ replayOutcome | ReplayRecord {replayOutcome} <- replayedF ] == [ReplayPassed])
    , check ("on a sound platform six chosen moves pass: " <> show [ operation | StepRecord {kind = KindSettle, operation} <- playedS ]) (QC.isSuccess resS && null missingS && length [ () | StepRecord {kind = KindSettle} <- playedS ] == length scriptS)
    , check ("that case too is one the engine's walk plays: " <> show againS) (againS == Right ())
    , check "and replays as passed, every step's record the same" ([ replayOutcome | ReplayRecord {replayOutcome} <- replayedS ] == [ReplayPassed] && concat [ map shape replaySteps | ReplayRecord {replaySteps} <- replayedS ] == map shape playedS)
    , check ("on the sound platform each of its " <> show (length listedS) <> " pauses lists what its place allows, a replacement at every one but the first: " <> show (map length listedS) <> " ways")
        (map (Set.fromList . map (\Option {what} -> what)) listedS == waysAt (length scriptS + 1))
    ]

-- | What the pauses of a play on a sound platform list, by name: a stop and a new order at the first, and a
-- replacement too at each one after it (every order there has been acknowledged).
waysAt :: Int -> [Set.Set Text]
waysAt pauses = take pauses (Set.fromList ["stop", "begin send850"] : repeat (Set.fromList ["stop", "begin send850", "begin replace850"]))

-- | Question 4, on the toy: how long a pause's listing takes as a case grows (the things a pick chooses among
-- grow with it), and what a move takes in all.
listingCost :: IO [Bool]
listingCost = do
  putStrLn "question 4, what listing the moves costs (the toy program):"
  pf <- newPlatform False True
  let script = concat (replicate 100 ["begin send850", "begin replace850"])
  (listed, took, res, played, _, _, missing) <- chosen pf script
  let micros = map (\ns -> fromIntegral ns / 1000 :: Double) took
      at k = if k < length micros then micros !! k else 0
      settles = length [ () | StepRecord {kind = KindSettle} <- played ]
      median = if null micros then 0 else sort micros !! (length micros `div` 2)
      slowest = maximum (0 : micros)
  sequence
    [ check ("200 chosen moves pass: " <> show settles <> " settled, " <> show (length played) <> " steps") (QC.isSuccess res && null missing && settles == 200)
    , check ("every one of its " <> show (length listed) <> " pauses lists what its place allows (200 moves and the stop after them)") (map (Set.fromList . map (\Option {what} -> what)) listed == waysAt 201)
    -- the limits are a person's wait, not the toy's speed: a listing is a thousandth of what a pause may take
    , check ("a listing takes (microseconds) at pause 1, 50, 100, 200: " <> show (map (\k -> round (at k) :: Int) [0, 49, 99, 199]) <> "; the median " <> show (round median :: Int) <> " (under 1000), the slowest " <> show (round slowest :: Int) <> " (under 100000)")
        (length micros == 201 && median < 1000 && slowest < 100000)
    ]
