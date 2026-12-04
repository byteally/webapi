{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | SPIKE, zenbridge #2920 (step-through, stage 2). Not for merging.
--
-- Two things the spike asks:
--
-- 1. the replay walk resumed one item at a time ('Walk', 'advanceItem',
--    'replayStepwise'): "Test.WebApi.Replay".'replayTest' consumes a case
--    in one pass; here the walk's position is a value, and each item moves
--    it on;
-- 2. a case played one step at a time, the state kept between steps
--    ('propStepwiseCase', 'propStepwiseChosen'): quickcheck-dynamic's
--    @runSteps@ (exported by the spike's copy of the fork) called with one
--    step, on the state and the environment the steps before it left.
--
-- 'propStepwiseCase' plays a known case that way, a call made before each
-- move (the pause). 'propStepwiseChosen' plays a case nobody drew whole:
-- at each pause it lists what the program allows next and plays the one
-- its caller chooses, and hands back the case as played.
module Test.WebApi.Stepwise
  ( Walk
  , walkStart
  , walkTest
  , advanceItem
  , replayStepwise
  , propStepwiseCase
  , Option (..)
  , propStepwiseChosen
  ) where

import           Control.Exception (catch, evaluate)
import           Control.Monad (foldM, forM, when)
import           Control.Monad.Reader
import           Data.IORef
import           Data.Word (Word64)
import           GHC.Clock (getMonotonicTimeNSec)
import qualified Data.Map.Strict as M
import           Data.Proxy (Proxy (..))
import           Data.Reflection (Reifies, reflect)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Typeable (Typeable)
import           Test.QuickCheck (Property)
import qualified Test.QuickCheck as QC
import           Test.QuickCheck.DynamicLogic (DynLogicModel)
import           Test.QuickCheck.DynamicLogic.Internal
  ( DynLogic (..), DynLogicTest (DLScript), TestContinuation (..), TestSequence (..), Witnesses (..)
  , initialStateFor, stepDLStep, stepDLWitness )
import           Test.QuickCheck.DynamicLogic.Quantify (Quantification (..), QuantifyConstraints, generateQ, isEmptyQ)
import           Test.QuickCheck.Monadic (PropertyM, monadic, monitor)
import qualified Test.QuickCheck.Monadic as QCM
import           Test.QuickCheck.StateModel
  ( Action, ActionWithPolarity (..), Annotated (..), Any (..), Env, RunModel (..), Step (..), StateModel
  , computeNextState, computePrecondition, mkVar, runSteps )
import           Test.WebApi (WebApiSessions)
import           Test.WebApi.Case
import           Test.WebApi.Prediction (MoveInconclusive (..))
import           Test.WebApi.Replay (ReplayHooks (..), webApiReplayHooks)
import           Test.WebApi.StateModel
import           Test.WebApi.Trace (Recorder, StepKind (..), beginCaseWith, kindText)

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
  , stepNo :: Int
    -- ^ the steps played so far
  , formula :: DynLogic st
    -- ^ what the program allows from here
  , played :: [Either AnyPick (Step st)]
    -- ^ newest first
  }

walkStart :: StateModel st => DynLogic st -> Walk st
walkStart d = Walk {state = initialStateFor d, nextVar = 0, moves = M.empty, stepNo = 0, formula = d, played = []}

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
-- that value stays open (quickcheck-dynamic's own step, 'stepDLWitness').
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
-- open ('stepDLStep').
advanceMove :: forall st. DynLogicModel st => ReplayHooks st -> Walk st -> MoveRecord -> Either Text (Step st, Walk st)
advanceMove ReplayHooks {sameMove, rebuildMove} Walk {state, nextVar, moves, stepNo, formula, played} m@MoveRecord {n} =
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
                          , stepNo = stepNo + 1, formula = stepDLStep formula state step, played = Right step : played } )

-- | The walk moved on by one item of a case.
advanceItem :: DynLogicModel st => ReplayHooks st -> Walk st -> CaseItem -> Either Text (Walk st)
advanceItem hooks w = \case
  ItemPick p -> advancePick w p
  ItemMove m -> snd <$> advanceMove hooks w m

-- | 'Test.WebApi.Replay.replayTest', by 'advanceItem' alone: the items
-- handed over one at a time, none looked at before its turn.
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
-- Played one step at a time

-- | A play of the spike's: the engine's own wrapper ("Test.WebApi.DynamicLogic".@propApiWithCase@), its
-- @runActions@ replaced by the body given.
stepwiseProperty :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Proxy s
  -> Maybe Recorder
  -> (forall a. WebApiSessions apps a -> IO a)
  -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ()
  -> Property
stepwiseProperty _ rec webapiRunner body =
  monadic (\m -> QC.ioProperty (newWebApiSessionsCxt rec >>= \cxt -> webapiRunner (runReaderT m cxt) `catch` inconclusive)) $ do
    mapM_ (\r -> QCM.run (liftIO (beginCaseWith r Nothing))) rec
    QCM.run (lift caseBegins)
    body
    QCM.assert True
  where
    WebApiGlobalStateModel {appMoveHost = MoveHost {caseBegins}} = reflect (Proxy @s)
    inconclusive MoveInconclusive {move = mv, why} =
      pure (QC.counterexample ("move " ++ T.unpack mv ++ " is inconclusive: " ++ T.unpack why) (QC.property QC.Discard))

-- | A known case played one step at a time. No step is looked for in the
-- program before the one before it has been played: each item moves the
-- walk on ('advanceItem'), and a step is played at once on the state and
-- the environment the steps before it left (@runSteps@ with one step).
-- @pause@ is called before each move's begin step, with the move's number
-- among the case's steps and its name; it may take as long as it likes.
propStepwiseCase :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Proxy s
  -> Maybe Recorder
  -> (forall a. WebApiSessions apps a -> IO a)
  -> DynLogic (ApiState s c xstate apps)
  -> (Int -> Text -> IO ())
  -> [CaseItem]
  -> Property
propStepwiseCase ps rec webapiRunner dl pause items0 = stepwiseProperty ps rec webapiRunner (go (walkStart dl) [] items0)
  where
    go :: Walk (ApiState s c xstate apps) -> Env -> [CaseItem] -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ()
    go _ _ [] = pure ()
    go w env (item : rest) = case item of
      ItemPick p -> case advancePick w p of
        Left why -> blocked why
        Right w' -> go w' env rest
      ItemMove m@MoveRecord {n, kind, fqn} -> do
        when (kind == kindText KindBegin) (QCM.run (liftIO (pause n fqn)))
        case advanceMove webApiReplayHooks w m of
          Left why -> blocked why
          Right (step, w'@Walk {}) -> do
            let Walk {state = before} = w
            (_, env', _, _) <- runSteps before env [step]
            go w' env' rest
    blocked why = do
      monitor (QC.counterexample ("the program no longer plays the case: " <> T.unpack why))
      QCM.assert False

-- | What the program allows at a pause.
data Option = Option
  { what :: Text
    -- ^ @stop@, or the step's kind and name (@begin send850@)
  , picks :: Int
    -- ^ the values drawn on the way to it
  }
  deriving (Eq, Show)

-- | A way on from a point of the program: the picks drawn on it, then a
-- stop or a step.
data Way st where
  WayStop :: [AnyPick] -> Way st
  WayStep :: (Typeable a, Eq (Action st a), Show (Action st a)) => [AnyPick] -> ActionWithPolarity st a -> Way st

-- | Every way on from a formula, a value drawn at each pick on it. A
-- choice that allows nothing (a move whose pick finds no thing) gives no
-- way: its name is not in the formula.
waysOn :: DynLogic st -> QC.Gen [Way st]
waysOn d = fmap concat . forM (leaves d) $ \case
  Stop -> pure [WayStop []]
  After aw _ -> pure [WayStep [] aw]
  ForAll q k
    | isEmptyQ q -> pure []
    | otherwise -> do
        x <- generateQ q
        map (drawn (PickOf x)) <$> waysOn (k x)
  _ -> pure []
  where
    drawn pk = \case
      WayStop pks -> WayStop (pk : pks)
      WayStep pks aw -> WayStep (pk : pks) aw

-- | A case nobody drew whole, played a move at a time: at each pause the
-- ways the program allows are listed and @choose@ picks one by its place
-- in the list (or stops), told how long the listing took (ns); its picks are taken, its step played, and the
-- rest of its move played to its settle step, each value its steps draw
-- drawn there and then. The test as played is left in the reference when
-- the case ends, so it can be kept as a regression case
-- ("Test.WebApi.Replay".'Test.WebApi.Replay.caseItemsOf').
propStepwiseChosen :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Proxy s
  -> Maybe Recorder
  -> (forall a. WebApiSessions apps a -> IO a)
  -> DynLogic (ApiState s c xstate apps)
  -> (Word64 -> [Option] -> IO (Maybe Int))
  -> IORef (Maybe (DynLogicTest (ApiState s c xstate apps)))
  -> Property
propStepwiseChosen ps rec webapiRunner dl choose out = stepwiseProperty ps rec webapiRunner (pauseAt (walkStart dl) [])
  where
    io :: IO a -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) a
    io = QCM.run . liftIO
    keep w = io (writeIORef out (Just (walkTest w)))
    -- between two moves: what can be played, and the caller's choice
    pauseAt :: Walk (ApiState s c xstate apps) -> Env -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ()
    pauseAt w@Walk {formula} env = do
      keep w
      t0 <- io getMonotonicTimeNSec
      ways <- io (QC.generate (waysOn formula))
      opts <- io (evaluate (forceOptions (map optionOf ways)))
      t1 <- io getMonotonicTimeNSec
      chosen <- io (choose (t1 - t0) opts)
      case chosen >>= \k -> if k >= 0 && k < length ways then Just (ways !! k) else Nothing of
        Nothing -> pure ()
        Just (WayStop _) -> pure ()
        Just (WayStep pks aw) -> do
          (kd, w', env') <- takeWay w env pks aw
          if kd == KindBegin then inMove w' env' else pauseAt w' env'
    -- inside a move: its steps as the program gives them, to its settle step
    inMove :: Walk (ApiState s c xstate apps) -> Env -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ()
    inMove w@Walk {formula} env = do
      ways <- io (QC.generate (waysOn formula))
      case [ (pks, Some aw) | WayStep pks aw <- ways ] of
        [] -> monitor (QC.counterexample "the program stops inside a move") >> QCM.assert False
        (pks, Some aw@ActionWithPolarity {}) : _ -> do
          (kd, w', env') <- takeWay w env pks aw
          if kd == KindSettle then pauseAt w' env' else inMove w' env'
    takeWay :: forall a. (Typeable a, Eq (Action (ApiState s c xstate apps) a), Show (Action (ApiState s c xstate apps) a))
      => Walk (ApiState s c xstate apps) -> Env -> [AnyPick] -> ActionWithPolarity (ApiState s c xstate apps) a
      -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) (StepKind, Walk (ApiState s c xstate apps), Env)
    takeWay w0 env pks aw = do
      let Walk {state, nextVar, moves, stepNo, formula, played} = foldl (\w (PickOf a) -> witnessed a w) w0 pks
          v = mkVar nextVar
          step = v := aw
          (kd, _, _) = moveIdentity (unWebApiAction (polarAction aw))
          w' = Walk { state = computeNextState state aw v, nextVar = nextVar + 1, moves = M.insert (stepNo + 1) nextVar moves
                    , stepNo = stepNo + 1, formula = stepDLStep formula state step, played = Right step : played }
      QCM.pre (computePrecondition state aw)
      keep w'
      (_, env', _, _) <- runSteps state env [step]
      pure (kd, w', env')
    witnessed :: forall a. QuantifyConstraints a => a -> Walk (ApiState s c xstate apps) -> Walk (ApiState s c xstate apps)
    witnessed a w@Walk {formula, played} = w {formula = stepDLWitness formula a, played = Left (PickOf a) : played}
    forceOptions os = sum [ T.length what + picks | Option {what, picks} <- os ] `seq` os
    optionOf :: Way (ApiState s c xstate apps) -> Option
    optionOf = \case
      WayStop pks -> Option {what = "stop", picks = length pks}
      WayStep pks aw ->
        let (kd, _, op) = moveIdentity (unWebApiAction (polarAction aw))
        in Option {what = kindText kd <> " " <> op, picks = length pks}
