{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | A case played one step at a time (zenbridge #2920): the step loop.
--
-- "Test.WebApi.Replay".'replayTest' walks a case through its program in
-- one pass and @runActions@ then plays the whole test. Here the walk's
-- position is a value ('Walk') that each item of the case moves on
-- ('advanceItem'), and each step is played as soon as the walk reaches it,
-- on the state and the environment the steps before it left
-- (quickcheck-dynamic's @runSteps@, called with one step). Between two
-- steps the play can wait for as long as it likes: before each of a
-- scenario's moves it calls its host ('MoveNext') and plays the move when
-- the call returns.
--
-- Two plays are built on it, the two a recorded run has:
--
-- * 'replayCasesStepped': regression cases, as
--   "Test.WebApi.DynamicLogic".'Test.WebApi.DynamicLogic.replayCasesDL'
--   plays them;
-- * 'propDLStepped': a case drawn by the property, as
--   'Test.WebApi.DynamicLogic.propDLTraced' draws its cases, and not
--   narrowed: the property has no shrinker, so a case that fails is the
--   run's finding as it was played.
--
-- Both record as the plays they stand in for: the same steps, the same
-- close, the same phases. This replaces the recorder's call before a move
-- (webapi-test 0.8.0.0's @withBeforeMove@, made from the state model's
-- @perform@), which every play of a property went through, a narrowing
-- try included.
module Test.WebApi.Stepwise
  ( -- * The walk, one item at a time
    Walk
  , walkStart
  , walkTest
  , advanceItem
  , replayStepwise
    -- * Before a move
  , MoveNext (..)
    -- * The plays
  , propDLStepped
  , replayCasesStepped
  ) where

import           Control.Applicative ((<|>))
import           Control.Exception (catch)
import           Control.Monad (foldM, forM_)
import           Control.Monad.Reader
import           Data.List (find)
import qualified Data.Map.Strict as M
import           Data.Proxy (Proxy (..))
import           Data.Reflection (Reifies, reflect)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Typeable (Typeable)
import           Test.QuickCheck (Property)
import qualified Test.QuickCheck as QC
import           Test.QuickCheck.DynamicLogic (DL, DynLogicModel, runDL)
import           Test.QuickCheck.DynamicLogic.Internal
  ( DynFormula (..), DynLogic (..), DynLogicTest (DLScript), TestContinuation (..), TestSequence (..), Witnesses (..)
  , applyMonitoring, generateDLTest, initialStateFor, stepDLStep, stepDLWitness, validDLTest )
import           Test.QuickCheck.DynamicLogic.Quantify (Quantification (..), QuantifyConstraints)
import qualified Test.QuickCheck.DynamicLogic.Utils as QCU
import           Test.QuickCheck.Monadic (PropertyM, monadic, monitor)
import qualified Test.QuickCheck.Monadic as QCM
import           Test.QuickCheck.StateModel
  ( Action, ActionWithPolarity (..), Annotated (..), Any (..), Env, Polarity, RunModel (..), Step (..), StateModel
  , computeNextState, computePrecondition, initialAnnotatedState, mkVar, runSteps )
import           Test.WebApi (WebApiSessions)
import           Test.WebApi.Budget (unbudgeted)
import           Test.WebApi.Case
import           Test.WebApi.Prediction (MoveInconclusive (..))
import           Test.WebApi.Replay (ReplayHooks (..), caseItemsOf, webApiReplayHooks)
import           Test.WebApi.StateModel
import           Test.WebApi.Trace
  ( Phase, Recorder, ReplayOutcome (..), ReplayRecord (..), StepInfo, StepRecord (..)
  , beginCaseWith, beginReplay, noteReplay, phaseNow, recordedProperty, sealStep, stepsFailure, takeSteps )

-- ---------------------------------------------------------------------------
-- The walk, one item at a time

-- | A pick, whatever its type.
data AnyPick where
  PickOf :: QuantifyConstraints a => a -> AnyPick

-- | Where a case is in its program: everything 'replayTest' carries from
-- one item to the next, as a value.
data Walk st = Walk
  { state :: Annotated st
  , nextVar :: Int
  , moves :: M.Map Int Int
    -- ^ a step's number in its case, to the variable it bound
  , formula :: DynLogic st
    -- ^ what the program allows from here
  , played :: [Either AnyPick (Step st)]
    -- ^ newest first
  }

-- | A case's walk before its first item.
walkStart :: StateModel st => DynLogic st -> Walk st
walkStart d = Walk {state = initialStateFor d, nextVar = 0, moves = M.empty, formula = d, played = []}

-- | The test the walk has played so far.
walkTest :: Walk st -> DynLogicTest st
walkTest Walk {played} = DLScript (foldl (flip cons) (TestSeq (Do ContStop)) played)
  where
    cons :: Either AnyPick (Step st) -> TestSequence st -> TestSequence st
    cons (Left (PickOf a)) (TestSeq w) = TestSeq (Witness a w)
    cons (Right st) t = TestSeq (Do (ContStep st t))

-- | What a formula offers next, its choices opened: each is a stop, a
-- step, a drawn step, a pick or an error.
leaves :: DynLogic st -> [DynLogic st]
leaves = \case
  Alt _ a b -> leaves a ++ leaves b
  Stopping d -> leaves d
  Weight _ d -> leaves d
  Monitor _ d -> leaves d
  EmptySpec -> []
  d -> [d]

-- | The walk moved on by a pick: the first choice that draws a value of
-- the pick's type and allows it gives the value; every choice that takes
-- that value stays open (quickcheck-dynamic's own step, @stepDLWitness@).
advancePick :: forall st. DynLogicModel st => Walk st -> PickRecord -> Either Text (Walk st)
advancePick w@Walk {moves, formula, played} p = case firstJust (map taken (leaves formula)) of
  Nothing -> Left "a pick the program does not draw here, or no longer allows"
  Just (pk, d') -> Right w {formula = d', played = Left pk : played}
  where
    taken :: DynLogic st -> Maybe (AnyPick, DynLogic st)
    taken = \case
      ForAll q _ -> case decodePick (\m -> M.findWithDefault (-1) m moves) p of
        Right a | isaQ q a -> Just (PickOf a, stepDLWitness formula a)
        _ -> Nothing
      _ -> Nothing

-- | The walk moved on by a step of the case: the first choice that plays
-- the case's move gives the step; every choice that plays that step stays
-- open (@stepDLStep@).
advanceMove :: forall st. DynLogicModel st => ReplayHooks st -> Walk st -> MoveRecord -> Either Text (Step st, Walk st)
advanceMove ReplayHooks {sameMove, rebuildMove} Walk {state, nextVar, moves, formula, played} m@MoveRecord {n} =
  firstRight ("the program allows nothing at move " <> tshow n) (map taken (leaves formula))
  where
    taken :: DynLogic st -> Either Text (Step st, Walk st)
    taken = \case
      After aw _ -> case sameMove state (polarAction aw) m of
        Just why -> Left why
        Nothing -> stepped aw
      AfterAny _ -> case rebuildMove state moves m of
        Left why -> Left ("move " <> tshow n <> ": " <> why)
        Right (Some aw@ActionWithPolarity {}) -> stepped aw
      Stop -> Left ("the program stops before move " <> tshow n)
      ForAll {} -> Left ("the program draws a value before move " <> tshow n <> ", which the case does not")
      Error msg _ -> Left ("the program fails here: " <> T.pack msg)
      _ -> Left "the program allows nothing here"
    stepped :: forall a. (Typeable a, Eq (Action st a), Show (Action st a)) => ActionWithPolarity st a -> Either Text (Step st, Walk st)
    stepped aw
      | not (computePrecondition state aw) = Left ("move " <> tshow n <> " is not allowed where the program now plays it")
      | otherwise =
          let v = mkVar nextVar
              step = v := aw
          in Right ( step
                   , Walk { state = computeNextState state aw v, nextVar = nextVar + 1, moves = M.insert n nextVar moves
                          , formula = stepDLStep formula state step, played = Right step : played } )

-- | The walk moved on by one item of a case.
advanceItem :: DynLogicModel st => ReplayHooks st -> Walk st -> CaseItem -> Either Text (Walk st)
advanceItem hooks w = \case
  ItemPick p -> advancePick w p
  ItemMove m -> snd <$> advanceMove hooks w m

-- | "Test.WebApi.Replay".'Test.WebApi.Replay.replayTest', by 'advanceItem'
-- alone: the items handed over one at a time, none looked at before its
-- turn. It gives the test 'replayTest' gives, for a case and for every
-- prefix of one, and refuses what it refuses (the engine's own suite holds
-- the two against each other over cases drawn from a program).
replayStepwise :: DynLogicModel st => ReplayHooks st -> DynLogic st -> [CaseItem] -> Either Text (DynLogicTest st)
replayStepwise hooks d items = walkTest <$> foldM (advanceItem hooks) (walkStart d) items

firstJust :: [Maybe a] -> Maybe a
firstJust = \case
  [] -> Nothing
  Just a : _ -> Just a
  Nothing : rest -> firstJust rest

-- | The first that is right; else the last reason, or the one given when
-- there is nothing to try.
firstRight :: Text -> [Either Text a] -> Either Text a
firstRight none = go (Left none)
  where
    go e [] = e
    go _ (Right a : _) = Right a
    go _ (Left why : rest) = go (Left why) rest

tshow :: Show a => a -> Text
tshow = T.pack . show

-- ---------------------------------------------------------------------------
-- Before a move

-- | A scenario's move about to be played: the play it is in, its name, and
-- where it was written. What a stepped play's host is called with before
-- the move's begin step is performed.
--
-- * The call is made on the thread that plays the case, with asynchronous
--   exceptions as the case has them: it may block for as long as it likes.
--   Every step before the move is final by then, and a recorder with a
--   sink has handed it over.
-- * It answers nothing. A caller that wants the play to stop there cuts
--   the run, and a call that is blocked is interrupted as a move's settle
--   is ("Test.WebApi.Trace".'Test.WebApi.Trace.closeCut' then closes the
--   case at the last step it made).
-- * What it allocates is not counted against the case's or the move's
--   allocation budget ("Test.WebApi.Budget"): the wait is not the case's
--   work.
data MoveNext = MoveNext
  { phase :: Phase
  , name :: Text
  , info :: StepInfo
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plays

-- | A play on the step loop, as "Test.WebApi.DynamicLogic" starts every
-- play of a case: a context of its own, the recorder told the case begins
-- (and how a regression case would keep it), the host told too; a move
-- that did not settle stops the case as neither passed nor failed.
steppedProperty :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Proxy s
  -> Recorder
  -> Maybe (Int, [CaseItem])
  -> (forall a. WebApiSessions apps a -> IO a)
  -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ()
  -> Property
steppedProperty _ rec kept webapiRunner body =
  monadic (\m -> QC.ioProperty (newWebApiSessionsCxt (Just rec) >>= \cxt -> webapiRunner (runReaderT m cxt) `catch` inconclusive)) $ do
    QCM.run (liftIO (beginCaseWith rec kept))
    QCM.run (lift caseBegins)
    monitor (QC.counterexample "\nExecution\n")
    body
    QCM.assert True
  where
    WebApiGlobalStateModel {appMoveHost = MoveHost {caseBegins}} = reflect (Proxy @s)
    inconclusive MoveInconclusive {move = mv, why} =
      pure (QC.counterexample ("move " ++ T.unpack mv ++ " is inconclusive: " ++ T.unpack why) (QC.property QC.Discard))

-- | A case's items played one step at a time. No step is looked for in the
-- program before the one before it has been played: each item moves the
-- walk on, and a step is played at once on the state and the environment
-- the steps before it left. @ahead@ is called before each move's begin
-- step, once the steps before it are final.
steppedBody :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Recorder
  -> (MoveNext -> IO ())
  -> DynLogic (ApiState s c xstate apps)
  -> [CaseItem]
  -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ()
steppedBody rec ahead dl items0 = do
  -- what @runActions@ tabulates of a test, said of the case as a whole
  monitor (QC.tabulate "# of actions" [bucket (length [ () | ItemMove _ <- items0 ])])
  (names, polars) <- go (walkStart dl) [] [] [] items0
  monitor (QC.tabulate "Actions" (reverse names))
  monitor (QC.tabulate "Action polarity" (map show (reverse polars)))
  where
    go :: Walk (ApiState s c xstate apps) -> Env -> [String] -> [Polarity] -> [CaseItem]
       -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ([String], [Polarity])
    go _ _ names polars [] = pure (names, polars)
    go w env names polars (item : rest) = case item of
      ItemPick p -> case advancePick w p of
        Left why -> blocked why
        Right w' -> go w' env names polars rest
      ItemMove m -> case advanceMove webApiReplayHooks w m of
        Left why -> blocked why
        Right (step, w') -> do
          forM_ (beginOf step) $ \(nm, i) -> QCM.run . liftIO . unbudgeted $ do
            -- a step before the move that was never sealed is final now
            sealStep rec
            ph <- phaseNow rec
            ahead MoveNext {phase = ph, name = nm, info = i}
          let Walk {state = before} = w
          (_, env', ns, ps) <- runSteps before env [step]
          go w' env' (reverse ns ++ names) (reverse ps ++ polars) rest
    blocked why = do
      monitor (QC.counterexample ("the program no longer plays the case: " <> T.unpack why))
      QCM.assert False
      pure ([], [])
    beginOf :: Step (ApiState s c xstate apps) -> Maybe (Text, StepInfo)
    beginOf (_ := ActionWithPolarity {polarAction = act}) = case unWebApiAction act of
      MoveBegin nm i -> Just (nm, i)
      _ -> Nothing
    bucket :: Int -> String
    bucket n = let (a, b) = range n in show a ++ " - " ++ show b
      where
        range k
          | k < 100 = (d * 10, d * 10 + 9)
          | otherwise = let (a, b) = range d in (a * 10, b * 10 + 9)
          where d = div k 10

-- | 'Test.WebApi.DynamicLogic.propDLTraced' on the step loop: the property
-- draws its cases as that one does (the same generator, so the same case
-- under the same seed and size), plays each one step at a time, calling
-- @ahead@ before each of its moves, and narrows nothing: there is no
-- shrinker, so a case that fails is the run's finding as it was played
-- (the trace's @narrowed@ is the failing case itself). Each case is closed
-- into the recorder as QuickCheck finishes it, with the case as a
-- regression case would keep it.
propDLStepped :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Recorder
  -> Proxy s
  -> (forall a. WebApiSessions apps a -> IO a)
  -> (MoveNext -> IO ())
  -> DL (ApiState s c xstate apps) ()
  -> Property
propDLStepped rec ps webapiRunner ahead d = recordedProperty rec $
  QCU.withSize $ \n ->
    let dl = unDynFormula (runDL initialAnnotatedState d) n
    in QC.forAllShrinkBlind (QC.Smart 0 <$> QC.sized (generateDLTest dl)) (const []) $ \(QC.Smart _ test) ->
         let items = caseItemsOf test
         in validDLTest test . applyMonitoring dl test $
              steppedProperty ps rec (Just (n, items)) webapiRunner (steppedBody rec ahead dl items)

-- | 'Test.WebApi.DynamicLogic.replayCasesDL' on the step loop: each
-- regression case played once against the program as it is now, one step
-- at a time, @ahead@ called before each of its moves; how it fared noted
-- in the recorder as that one notes it. A case the program no longer plays
-- is noted as such, with why, before any of it is played.
replayCasesStepped :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Recorder
  -> Proxy s
  -> (forall a. WebApiSessions apps a -> IO a)
  -> (MoveNext -> IO ())
  -> DL (ApiState s c xstate apps) ()
  -> [CaseRecord]
  -> IO ()
replayCasesStepped rec ps webapiRunner ahead d kept = forM_ (zip [1 ..] kept) $ \(k, CaseRecord {size, items}) -> do
  let dl = unDynFormula (runDL initialAnnotatedState d) size
  case replayStepwise webApiReplayHooks dl items of
    Left why -> noteReplay rec ReplayRecord {caseNumber = k, replayOutcome = CantReplay, replayAt = Nothing, replayWhy = Just why, replaySteps = []}
    Right test -> do
      beginReplay rec k
      -- played once: a case that is discarded (a move that did not settle)
      -- is not drawn again, it is the same case
      res <- QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 1, QC.maxShrinks = 0, QC.maxDiscardRatio = 1, QC.chatty = False}
               (validDLTest test . applyMonitoring dl test $ steppedProperty ps rec Nothing webapiRunner (steppedBody rec ahead dl items))
      steps <- takeSteps rec
      let (at, why) = stepsFailure steps
          unsettled = find (\StepRecord {inconclusive} -> inconclusive /= Nothing) steps
          qcWhy = case res of
            QC.Failure {QC.reason = r} -> Just (T.pack r)
            _ -> Nothing
          outcome = case (unsettled, res) of
            (Just _, _) -> ReplayInconclusive
            (_, QC.Success {}) -> ReplayPassed
            (_, QC.GaveUp {}) -> CantReplay
            _ -> ReplayFailed
          replayWhy = case outcome of
            CantReplay -> Just "the program discards it"
            ReplayInconclusive -> unsettled >>= \StepRecord {inconclusive} -> inconclusive
            _ -> why <|> qcWhy
      noteReplay rec ReplayRecord {caseNumber = k, replayOutcome = outcome, replayAt = at, replayWhy, replaySteps = steps}
