{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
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
    -- * A play that only waits before each move
  , MoveNext (..)
  , propDLStepped
  , replayCasesStepped
    -- * A play decided a move at a time
  , Stepper (..)
  , Pause (..)
  , Decision (..)
  , Choice (..)
  , Hold (..)
  , MoveWay (..)
  , WayPick (..)
  , Planned
  , PlannedMove (..)
  , plannedMove
  , ValueShown (..)
  , waiting
  , propDLChosen
  , replayCasesChosen
  ) where

import           Control.Applicative ((<|>))
import           Control.Exception (catch)
import           Control.Monad (foldM, forM_)
import           Control.Monad.Except (ExceptT, runExceptT, throwError)
import           Control.Monad.Reader
import           Data.Aeson (Value)
import           Data.Containers.ListUtils (nubOrd)
import           Data.List (find)
import qualified Data.Map.Strict as M
import           Data.Maybe (fromMaybe, isJust, isNothing)
import           Data.Proxy (Proxy (..))
import           Data.Reflection (Reifies, reflect)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Typeable (Typeable, eqT, (:~:) (..))
import           Test.QuickCheck (Property)
import           Test.QuickCheck.Gen (unGen)
import           Test.QuickCheck.Random (QCGen, mkQCGen)
import qualified Test.QuickCheck as QC
import           Test.QuickCheck.DynamicLogic (DL, DynLogicModel, runDL)
import           Test.QuickCheck.DynamicLogic.Internal
  ( DynFormula (..), DynLogic (..), DynLogicTest (DLScript), TestContinuation (..), TestSequence (..), Witnesses (..)
  , applyMonitoring, generateDLTest, initialStateFor, stepDLStep, stepDLWitness, validDLTest )
import           Test.QuickCheck.DynamicLogic.Quantify (Quantification (..), QuantifyConstraints, generateQ, isEmptyQ)
import qualified Test.QuickCheck.DynamicLogic.Utils as QCU
import           Test.QuickCheck.Monadic (PropertyM, monadic, monitor)
import qualified Test.QuickCheck.Monadic as QCM
import           Test.QuickCheck.StateModel
  ( Action, ActionWithPolarity (..), Annotated (..), Any (..), Env, LookUp, Polarity, RunModel (..), Step (..), StateModel
  , computeNextState, computePrecondition, initialAnnotatedState, lookUpVar, mkVar, runSteps )
import           Test.WebApi (WebApiSessions)
import           Test.WebApi.Budget (unbudgeted)
import           Test.WebApi.Case
import           Test.WebApi.Prediction (MoveInconclusive (..))
import           Test.WebApi.Replay (ReplayHooks (..), caseItemsOf, webApiReplayHooks)
import           Test.WebApi.StateModel
import           Test.WebApi.Trace
  ( Phase, Recorder, ReplayOutcome (..), ReplayRecord (..), StepInfo (..), StepKind (..), StepRecord (..)
  , beginCaseWith, beginReplay, caseAsPlayed, noteReplay, phaseNow, recordedProperty, sealStep, stepsFailure, takeSteps )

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
advancePick w p = snd <$> advancePickPlaced w p

-- | 'advancePick', with where the program writes the draw that takes the
-- pick, when its quantifier says so.
advancePickPlaced :: forall st. DynLogicModel st => Walk st -> PickRecord -> Either Text (Maybe PickPlace, Walk st)
advancePickPlaced w@Walk {moves, formula, played} p = case firstJust (map taken (leaves formula)) of
  Nothing -> Left "a pick the program does not draw here, or no longer allows"
  Just (plc, pk, d') -> Right (plc, w {formula = d', played = Left pk : played})
  where
    taken :: DynLogic st -> Maybe (Maybe PickPlace, AnyPick, DynLogic st)
    taken = \case
      ForAll q _ -> case decodePick (\m -> M.findWithDefault (-1) m moves) p of
        Right a | isaQ q a ->
          -- the quantifier's own word for its place: one of its draws says it
          let sample = if isEmptyQ q then Nothing else Just (unGen (generateQ q) (mkQCGen 0) 30)
              a' = maybe a (`pickLike` a) sample
          in Just (sample >>= pickPlace, PickOf a', stepDLWitness formula a')
        _ -> Nothing
      _ -> Nothing

-- | The walk moved on by a value the program draws here.
witnessed :: forall st a. (DynLogicModel st, QuantifyConstraints a) => a -> Walk st -> Walk st
witnessed a w@Walk {formula, played} = w {formula = stepDLWitness formula a, played = Left (PickOf a) : played}

-- | The walk moved on by a step the program allows here: the step, on the
-- next variable.
takeStep :: forall st a. (DynLogicModel st, Typeable a, Eq (Action st a), Show (Action st a)) => Walk st -> ActionWithPolarity st a -> Either Text (Step st, Walk st)
takeStep Walk {state, nextVar, moves, formula, played} aw
  | not (computePrecondition state aw) = Left "the step is not allowed where the program now plays it"
  | otherwise =
      let v = mkVar nextVar
          step = v := aw
      in Right ( step
               , Walk { state = computeNextState state aw v, nextVar = nextVar + 1, moves = M.insert (M.size moves + 1) nextVar moves
                      , formula = stepDLStep formula state step, played = Right step : played } )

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
-- The ways on from a point of the program

-- | A way on: the program may end here, or a step it allows, with the
-- picks drawn on the way to it and the weight its branch carries.
data Way st where
  WayEnd :: Way st
  WayStep :: (Typeable a, Eq (Action st a), Show (Action st a)) => Double -> [AnyPick] -> ActionWithPolarity st a -> Way st

-- | Every way on from a formula. A pick on the way to a step is one value
-- its quantifier draws (under the generator given), except a pick among
-- things ("Test.WebApi.Moves".'Test.WebApi.Moves.pickAt', which says what
-- it chose among): that one opens a way for each thing. A choice that
-- allows nothing (a move whose pick finds no thing) gives no way.
waysOn :: forall st. QCGen -> Int -> DynLogic st -> [Way st]
waysOn g size = go 1
  where
    go :: Double -> DynLogic st -> [Way st]
    go w = \case
      EmptySpec -> []
      Stop -> [WayEnd]
      Stopping d -> go w d
      Weight x d -> go (w * x) d
      Monitor _ d -> go w d
      Alt _ a b -> go w a ++ go w b
      After aw _ -> [WayStep w [] aw]
      ForAll q k
        | isEmptyQ q -> []
        | otherwise -> [ consPick (PickOf x) way | x <- candidates q, way <- go w (k x) ]
      AfterAny _ -> []
      Error _ _ -> []
    consPick pk = \case
      WayEnd -> WayEnd
      WayStep w pks aw -> WayStep w (pk : pks) aw
    candidates :: forall a. QuantifyConstraints a => Quantification a -> [a]
    candidates q =
      let x0 = unGen (generateQ q) g size
      in fromMaybe [x0] (positions q x0)
    -- a pick among things, at each of its positions
    positions :: forall a. QuantifyConstraints a => Quantification a -> a -> Maybe [a]
    positions q x0 = case eqT @a @(Written Int) of
      Just Refl | Just PickPlace {place = "thing" : _} <- pickPlace x0 ->
        Just (takeWhile (isaQ q) [ x0 {drawn = i} | i <- [0 .. 9999] ])
      _ -> Nothing

-- | A pick on the way to a move, as a case keeps it, with where it was
-- written and what it was drawn from when it says so.
data WayPick = WayPick
  { record :: PickRecord
  , placed :: Maybe PickPlace
  }
  deriving (Eq, Show)

-- | A move the program allows from here: its name, where it was written,
-- the weight its branch carries among the moves, and each way to begin it
-- (the picks before its begin step: one way for a move that picks nothing,
-- one for each thing a move's pick may take).
data MoveWay = MoveWay
  { name :: Text
  , info :: StepInfo
  , weight :: Double
  , alternatives :: [[WayPick]]
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- A move, worked out before it plays

-- | A value a move's steps draw, as whoever chooses the move is shown it:
-- its place among the move's draws (from 1), the pick as a case keeps it,
-- where it was written, and whether a value held for it did not fit and
-- was drawn again.
data ValueShown = ValueShown
  { index :: Int
  , pick :: PickRecord
  , placed :: Maybe PickPlace
  , redrawn :: Bool
  }
  deriving (Eq, Show)

-- | A value its chooser holds for a move's draw: the draw by its place
-- among the move's draws, the value as a case keeps one. @must@: a value
-- the draw could not have produced refuses the move (an edit); otherwise
-- it is drawn again, and the move says so ('ValueShown').
data Hold = Hold
  { index :: Int
  , value :: Value
  , must :: Bool
  }
  deriving (Eq, Show)

-- | A move worked out whole before any of it plays: the program walked
-- through it on the model alone, each of its values drawn (a program's way
-- on depends on the model only, which is how a run draws a whole case).
-- What whoever chooses it is shown: its name, where it was written, the
-- picks before its begin step, the values its steps draw and the fresh
-- values they will make (by label; made when the move plays), the move as
-- a case keeps it, and the model as it stands once the move has settled as
-- predicted.
data Planned st = Planned
  { name :: Text
  , info :: StepInfo
  , before :: [WayPick]
  , values :: [ValueShown]
  , freshValues :: [Text]
  , moveItems :: [CaseItem]
  , modelAfter :: st
  , toPlay :: [(Annotated st, Step st)]
    -- ^ each step with the state it plays from
  , walkAfter :: Walk st
  }

-- | A move worked out, as whoever is shown it reads it: 'Planned' without
-- the walk it carries.
data PlannedMove st = PlannedMove
  { name :: Text
  , info :: StepInfo
  , before :: [WayPick]
  , values :: [ValueShown]
  , freshValues :: [Text]
  , moveItems :: [CaseItem]
  , modelAfter :: st
  }

plannedMove :: Planned st -> PlannedMove st
plannedMove Planned {name, info, before, values, freshValues, moveItems, modelAfter} = PlannedMove {name, info, before, values, freshValues, moveItems, modelAfter}

-- | What comes next of a move the program is inside.
data Next st where
  NextPick :: QuantifyConstraints a => Quantification a -> Next st
  NextStep :: (Typeable a, Eq (Action st a), Show (Action st a)) => ActionWithPolarity st a -> Next st
  NextNone :: Text -> Next st

nextIn :: DynLogic st -> Next st
nextIn d = fromMaybe none (firstJust (map pickOf ls) <|> firstJust (map stepOf ls))
  where
    ls = leaves d
    pickOf = \case
      ForAll q _ | not (isEmptyQ q) -> Just (NextPick q)
      _ -> Nothing
    stepOf = \case
      After aw _ -> Just (NextStep aw)
      _ -> Nothing
    none = case ls of
      Error msg _ : _ -> NextNone ("the program fails here: " <> T.pack msg)
      AfterAny _ : _ -> NextNone "the move draws an action, which cannot be worked out before it plays"
      _ -> NextNone "the program stops inside the move"

-- | A step's kind, its name and where it was written.
identityOf :: forall s c xstate apps. StateModel xstate => Step (ApiState s c xstate apps) -> (StepKind, Maybe StepInfo, Text)
identityOf (_ := ActionWithPolarity {polarAction = act}) = moveIdentity (unWebApiAction act)

beginOf :: forall s c xstate apps. Step (ApiState s c xstate apps) -> Maybe (Text, StepInfo)
beginOf (_ := ActionWithPolarity {polarAction = act}) = case unWebApiAction act of
  MoveBegin nm i -> Just (nm, i)
  _ -> Nothing

-- | The items of a walk so far, as a case keeps them.
itemsOf :: forall s c xstate apps. StateModel xstate => Walk (ApiState s c xstate apps) -> [CaseItem]
itemsOf = caseItemsOf . walkTest

-- | A move drawn: the way taken to its begin step, then the program
-- walked to the move's settle step on the model, each value it draws
-- taken from the generator unless one is held for it.
planWay :: forall s c xstate apps.
  ( DynLogicModel xstate
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Walk (ApiState s c xstate apps) -> Way (ApiState s c xstate apps) -> [Hold] -> QC.Gen (Either Text (Planned (ApiState s c xstate apps)))
planWay _ WayEnd _ = pure (Left "the program ends here: no move to work out")
planWay w0 (WayStep _ pks aw) holds =
  let w1 = foldl (\w (PickOf a) -> witnessed a w) w0 pks
      Walk {state = st1} = w1
  in case takeStep w1 aw of
       Left why -> pure (Left why)
       Right (step, w2) -> case beginOf step of
         Nothing -> pure (Left "the step is not a move's begin")
         Just (nm, inf) -> runExceptT (inside nm inf w2 [(st1, step)] [] [] 1)
  where
    pre = [ WayPick {record = encodePick (const 0) a, placed = pickPlace a} | PickOf a <- pks ]
    inside :: Text -> StepInfo -> Walk (ApiState s c xstate apps) -> [(Annotated (ApiState s c xstate apps), Step (ApiState s c xstate apps))]
           -> [ValueShown] -> [Text] -> Int -> ExceptT Text QC.Gen (Planned (ApiState s c xstate apps))
    inside nm inf w steps vals made idx = case nextIn (formulaOf w) of
      NextNone why -> throwError why
      NextPick q -> do
        x0 <- lift (generateQ q)
        let plc = pickPlace x0
            PickRecord {pickType, written} = encodePick (const 0) x0
            named = maybe "" (\PickPlace {place} -> " (" <> T.intercalate "." place <> ")") plc
        (x, again) <- case find (\Hold {index} -> index == idx) holds of
          Nothing -> pure (x0, False)
          Just Hold {value = held, must} -> case decodePick (const 0) PickRecord {pickType, value = held, written} of
            Right cand | isaQ q cand, pickFits x0 cand -> pure (pickLike x0 cand, False)
            _ | must -> throwError ("value " <> tshow idx <> named <> " is not one its draw could have produced")
              | otherwise -> pure (x0, True)
        inside nm inf (witnessed x w) steps (ValueShown {index = idx, pick = encodePick (const 0) x, placed = plc, redrawn = again} : vals) made (idx + 1)
      NextStep saw -> case takeStep w saw of
        Left why -> throwError why
        Right (step, w') ->
          let Walk {state = stHere} = w
              (kd, _, op) = identityOf step
              steps' = (stHere, step) : steps
              made' = if kd == KindFresh then fromMaybe op (T.stripPrefix "fresh " op) : made else made
          in if kd == KindSettle
               then pure (plannedOf nm inf pre w0 w' steps' vals made')
               else inside nm inf w' steps' vals made' idx

formulaOf :: Walk st -> DynLogic st
formulaOf Walk {formula} = formula

plannedOf :: forall s c xstate apps. StateModel xstate
  => Text -> StepInfo -> [WayPick] -> Walk (ApiState s c xstate apps) -> Walk (ApiState s c xstate apps)
  -> [(Annotated (ApiState s c xstate apps), Step (ApiState s c xstate apps))] -> [ValueShown] -> [Text] -> Planned (ApiState s c xstate apps)
plannedOf nm inf pre w0 w' steps vals made =
  let Walk {state = stAfter} = w'
  in Planned
       { name = nm, info = inf, before = pre, values = reverse vals, freshValues = reverse made
       , moveItems = drop (length (itemsOf w0)) (itemsOf w')
       , modelAfter = underlyingState stAfter, toPlay = reverse steps, walkAfter = w' }

-- | A known case's next move, worked out from its items (the picks before
-- its begin step, then its steps to its settle step): what 'planWay' gives
-- of a move it draws, of the move the case kept.
planItems :: forall s c xstate apps.
  ( DynLogicModel xstate
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Walk (ApiState s c xstate apps) -> [CaseItem] -> Either Text (Planned (ApiState s c xstate apps))
planItems w0 = go w0 [] [] [] [] 1 Nothing
  where
    go w pre steps vals made idx begun = \case
      [] -> case begun of
        Nothing -> Left "the case's items hold no move's begin"
        Just (nm, inf) -> Right (plannedOf nm inf (reverse pre) w0 w steps vals made)
      ItemPick p : rest -> do
        (plc, w') <- advancePickPlaced w p
        case begun of
          Nothing -> go w' (WayPick {record = p, placed = plc} : pre) steps vals made idx begun rest
          Just _ -> go w' pre steps (ValueShown {index = idx, pick = p, placed = plc, redrawn = False} : vals) made (idx + 1) begun rest
      ItemMove m : rest -> do
        (step, w') <- advanceMove webApiReplayHooks w m
        let Walk {state = stHere} = w
            (kd, _, op) = identityOf step
            made' = if kd == KindFresh then fromMaybe op (T.stripPrefix "fresh " op) : made else made
        go w' pre ((stHere, step) : steps) vals made' idx (begun <|> beginOf step) rest

-- ---------------------------------------------------------------------------
-- A pause, and what is decided at it

-- | A scenario's move about to be played: the play it is in, its name, and
-- where it was written. What a play that only waits ('propDLStepped',
-- 'replayCasesStepped') calls its host with before the move's begin step
-- is performed.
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

-- | What whoever chooses asks to be worked out at a pause: the move by
-- the trail it was written at (none: one drawn by the weights the program
-- gives its moves here), which of its ways to begin (its place in the
-- move's 'alternatives'; none: one drawn), the values held for its draws,
-- and which attempt this is. The same choice at the same pause of a play
-- with the same seed gives the same move: another attempt draws again.
data Choice = Choice
  { move :: Maybe [Text]
  , alternative :: Maybe Int
  , holds :: [Hold]
  , attempt :: Int
  }
  deriving (Eq, Show)

-- | Between two moves of a play on the step loop. Every step before it is
-- final, and a recorder with a sink has handed it over.
data Pause s c xstate apps = Pause
  { phase :: Phase
  , number :: Int
    -- ^ the move it is before, counted in its case from 1
  , following :: Bool
    -- ^ whether the play follows a case: a known one, as far as it goes,
    -- until a move not its own is played
  , ahead :: Maybe (Planned (ApiState s c xstate apps))
    -- ^ the case's own next move, while the play follows a case (none: the
    -- case has no move left)
  , ways :: [MoveWay]
    -- ^ the moves the program allows from here
  , mayEnd :: Bool
    -- ^ whether the program may leave its moves here
  , model :: ApiState s c xstate apps
    -- ^ the model as it stands (its prediction: the things and their stages)
  , lookUp :: LookUp
    -- ^ the values the steps so far bound
  , soFar :: [CaseItem]
    -- ^ the case as played so far, as a regression case keeps one
  , plan :: Choice -> Either Text (Planned (ApiState s c xstate apps))
    -- ^ a move worked out, and none of it played
  }

-- | What a pause comes to: the case's own next move plays (the case ends
-- when it has none); another move plays, and the play follows no case from
-- there; or the case ends here (the program leaves its moves: what it
-- writes after them still plays).
data Decision st
  = PlayAhead
  | Play (Planned st)
  | EndCase

-- | Who decides at each pause of a play.
--
-- * @decide@ is called on the thread that plays the case and may block for
--   as long as it likes; what it allocates is charged to no budget. To
--   stop the play there, cut the run: a call that is blocked is
--   interrupted.
-- * @playing@ is told the case as it stands with the move about to play in
--   it (that move's number, the case's size, its items), before any of the
--   move is performed: what
--   a regression case of the play would keep, however the move comes out.
-- * @seed@ fixes what 'plan' draws: the same seed, pause and attempt draw
--   the same move.
data Stepper s c xstate apps = Stepper
  { seed :: Int
  , decide :: Pause s c xstate apps -> IO (Decision (ApiState s c xstate apps))
  , playing :: Int -> Int -> [CaseItem] -> IO ()
  }

-- | The stepper of a play that only waits: the case's own moves, each
-- once the host's call returns.
waiting :: (MoveNext -> IO ()) -> Stepper s c xstate apps
waiting told = Stepper
  { seed = 0
  , decide = \Pause {phase, ahead} -> case ahead of
      Just Planned {name, info} -> PlayAhead <$ told MoveNext {phase, name, info}
      Nothing -> pure PlayAhead
  , playing = \_ _ _ -> pure ()
  }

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

-- | What is left of a known case: nothing to play; a step outside any
-- move, with the picks before it; or its next move, from the picks before
-- its begin step to its settle step, and what follows.
data Segment
  = SegEnd
  | SegStep [PickRecord] MoveRecord [CaseItem]
  | SegMove [CaseItem] [CaseItem]

nextSegment :: [CaseItem] -> Segment
nextSegment items = case span isPick items of
  (_, []) -> SegEnd
  (pre, ItemMove m@MoveRecord {kind} : rest)
    | kind == "begin" ->
        let (body, rest') = break isSettle rest
        in case rest' of
             st : more -> SegMove (pre ++ ItemMove m : body ++ [st]) more
             [] -> SegMove (pre ++ ItemMove m : body) []
    | otherwise -> SegStep [ p | ItemPick p <- pre ] m rest
  (_, ItemPick _ : _) -> SegEnd
  where
    isPick = \case
      ItemPick _ -> True
      ItemMove _ -> False
    isSettle = \case
      ItemMove MoveRecord {kind} -> kind == "settle"
      ItemPick _ -> False

-- | A case played one step at a time, a decision taken before each of its
-- moves. No step is looked for in the program before the one before it
-- has been played, and a step is played at once on the state and the
-- environment the steps before it left.
--
-- While the play follows a known case (@items0@), a step outside any move
-- plays as the case has it, and before each move the stepper is asked
-- ('Pause', the case's move in @ahead@). Once a move of its own choosing
-- has played, it follows no case: a step outside any move plays as the
-- program gives it, and it is asked wherever the program allows a move. A
-- known case that has no move left ends when the stepper says the case's
-- own next plays.
steppedBody :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Recorder
  -> Stepper s c xstate apps
  -> DynLogic (ApiState s c xstate apps)
  -> Int
  -> [CaseItem]
  -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ()
steppedBody rec Stepper {seed, decide, playing} dl size items0 = do
  -- what @runActions@ tabulates of a test, said of the case as a whole
  monitor (QC.tabulate "# of actions" [bucket (length [ () | ItemMove _ <- items0 ])])
  (names, polars) <- go (walkStart dl) [] (Just items0) 1 ([], [])
  monitor (QC.tabulate "Actions" (reverse names))
  monitor (QC.tabulate "Action polarity" (map show (reverse polars)))
  where
    io :: IO a -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) a
    io = QCM.run . liftIO
    waysAt :: Int -> Walk (ApiState s c xstate apps) -> [Way (ApiState s c xstate apps)]
    waysAt k w = waysOn (mkQCGen (seed + k)) size (formulaOf w)
    beginsMove :: Way (ApiState s c xstate apps) -> Maybe (Text, StepInfo)
    beginsMove = \case
      WayStep _ _ ActionWithPolarity {polarAction = act} -> case unWebApiAction act of
        MoveBegin nm i -> Just (nm, i)
        _ -> Nothing
      WayEnd -> Nothing
    isStep = \case
      WayStep {} -> True
      WayEnd -> False
    go :: Walk (ApiState s c xstate apps) -> Env -> Maybe [CaseItem] -> Int -> ([String], [Polarity])
       -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ([String], [Polarity])
    go w env following k acc = case following of
      Just items -> case nextSegment items of
        SegEnd -> pauseAt True w env Nothing [] k acc
        SegMove seg rest -> pauseAt True w env (Just seg) rest k acc
        SegStep pre m rest -> case foldM advancePick w pre of
          Left why -> blocked why
          Right w1 -> case advanceMove webApiReplayHooks w1 m of
            Left why -> blocked why
            Right (step, w') -> do
              let Walk {state = stHere} = w1
              (env', acc') <- playStep stHere env step acc
              go w' env' (Just rest) k acc'
      Nothing ->
        let ws = waysAt k w
        in if any (isJust . beginsMove) ws
             then pauseAt False w env Nothing [] k acc
             else outside ws w env acc (\w' env' acc' -> go w' env' Nothing k acc')
    -- a step outside any move, as the program gives it: played, and on; none: the case is over
    outside ws w env acc on = case filter (\way -> isStep way && isNothing (beginsMove way)) ws of
      [] -> pure acc
      way : _ -> case viaWay w way of
        Left why -> blocked why
        Right (stHere, step, w') -> do
          (env', acc') <- playStep stHere env step acc
          on w' env' acc'
    -- the program left to its end with no move played: what it writes after its moves
    ending :: Int -> Int -> Walk (ApiState s c xstate apps) -> Env -> ([String], [Polarity])
           -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) ([String], [Polarity])
    ending fuel k w env acc
      | fuel <= 0 = pure acc
      | otherwise = outside (waysAt k w) w env acc (ending (fuel - 1) k)
    viaWay :: Walk (ApiState s c xstate apps) -> Way (ApiState s c xstate apps)
           -> Either Text (Annotated (ApiState s c xstate apps), Step (ApiState s c xstate apps), Walk (ApiState s c xstate apps))
    viaWay _ WayEnd = Left "the program ends here"
    viaWay w (WayStep _ pks aw) =
      let w1 = foldl (\x (PickOf a) -> witnessed a x) w pks
          Walk {state = stHere} = w1
      in (\(step, w') -> (stHere, step, w')) <$> takeStep w1 aw
    playStep :: Annotated (ApiState s c xstate apps) -> Env -> Step (ApiState s c xstate apps) -> ([String], [Polarity])
            -> PropertyM (ReaderT WebApiSessionsCxt (WebApiSessions apps)) (Env, ([String], [Polarity]))
    playStep stHere env step (names, polars) = do
      (_, env', ns, ps) <- runSteps stHere env [step]
      pure (env', (reverse ns ++ names, reverse ps ++ polars))
    pauseAt followed w env seg rest k acc = case traverse (planItems w) seg of
      Left why -> blocked why
      Right aheadPlan -> do
        let ws = waysAt k w
            moveWays = groupMoves [ (nm, i, wt, [ WayPick {record = encodePick (const 0) a, placed = pickPlace a} | PickOf a <- pks ])
                                  | way@(WayStep wt pks _) <- ws, Just (nm, i) <- [beginsMove way] ]
            mayEndHere = any (isNothing . beginsMove) ws
            played = itemsOf w
            planChoice Choice {move = asked, alternative, holds, attempt} =
              unGen (QC.variant k (QC.variant attempt (chosen asked alternative holds))) (mkQCGen seed) size
            chosen asked alternative holds =
              let moves = [ (i, wt, way) | way@(WayStep wt _ _) <- ws, Just (_, i) <- [beginsMove way] ]
                  trails = nubOrd [ trail | (StepInfo {trail}, _, _) <- moves ]
                  waysOf t = [ way | (StepInfo {trail}, _, way) <- moves, trail == t ]
                  weightOf t = case [ wt | (StepInfo {trail}, wt, _) <- moves, trail == t ] of
                    wt : _ -> max 1 (round (wt * 1000) :: Int)
                    [] -> 1
              in if null moves then pure (Left "the program allows no move here") else do
                   t <- maybe (QC.frequency [ (weightOf t', pure t') | t' <- trails ]) pure asked
                   case (waysOf t, alternative) of
                     ([], _) -> pure (Left ("the program allows no move " <> T.intercalate "." t <> " here"))
                     (alts, Just i)
                       | i >= 0 && i < length alts -> planWay w (alts !! i) holds
                       | otherwise -> pure (Left ("move " <> T.intercalate "." t <> " has no way " <> tshow i <> " here"))
                     (alts, Nothing) -> QC.elements alts >>= \way -> planWay w way holds
        d <- io . unbudgeted $ do
          -- a step before the move that was never sealed is final now
          sealStep rec
          ph <- phaseNow rec
          decide Pause { phase = ph, number = k, following = followed, ahead = aheadPlan, ways = moveWays, mayEnd = mayEndHere
                       , model = (\Walk {state = stNow} -> underlyingState stNow) w, lookUp = lookUpVar env, soFar = played, plan = planChoice }
        let playIt p@Planned {moveItems, toPlay, walkAfter} following' = do
              io . unbudgeted $ do
                caseAsPlayed rec size (played ++ moveItems)
                playing k size (played ++ moveItems)
              (env', acc') <- foldM (\(e, a) (stHere, step) -> playStep stHere e step a) (env, acc) toPlay
              p `seq` go walkAfter env' following' (k + 1) acc'
        case (d, aheadPlan) of
          (PlayAhead, Just p) -> playIt p (Just rest)
          -- a known case with no move left: it ends where it ends
          (PlayAhead, Nothing) -> pure acc
          (Play p, _) -> playIt p Nothing
          (EndCase, _) -> ending 1000 k w env acc
    blocked why = do
      monitor (QC.counterexample ("the program no longer plays the case: " <> T.unpack why))
      QCM.assert False
      pure ([], [])
    bucket :: Int -> String
    bucket n = let (a, b) = range n in show a ++ " - " ++ show b
      where
        range k
          | k < 100 = (d * 10, d * 10 + 9)
          | otherwise = let (a, b) = range d in (a * 10, b * 10 + 9)
          where d = div k 10

-- | Ways to moves, gathered by move (the trail it was written at), in the
-- order the program gives them.
groupMoves :: [(Text, StepInfo, Double, [WayPick])] -> [MoveWay]
groupMoves = foldl add []
  where
    add acc (nm, i@StepInfo {trail}, wt, pks) = case break (\MoveWay {info = StepInfo {trail = t}} -> t == trail) acc of
      (pre, mw@MoveWay {alternatives} : post) -> pre ++ mw {alternatives = alternatives ++ [pks]} : post
      (_, []) -> acc ++ [MoveWay {name = nm, info = i, weight = wt, alternatives = [pks]}]

-- | 'Test.WebApi.DynamicLogic.propDLTraced' on the step loop, a decision
-- taken before each move: the property draws its cases as that one does
-- (the same generator, so the same case under the same seed and size) and
-- plays each one step at a time, the stepper asked before each move with
-- the drawn case's own move ahead. It narrows nothing: there is no
-- shrinker, so a case that fails is the run's finding as it was played
-- (the trace's @narrowed@ is the failing case itself). Each case is closed
-- into the recorder as QuickCheck finishes it, with the case as played.
propDLChosen :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Recorder
  -> Proxy s
  -> (forall a. WebApiSessions apps a -> IO a)
  -> Stepper s c xstate apps
  -> DL (ApiState s c xstate apps) ()
  -> Property
propDLChosen rec ps webapiRunner stepper d = recordedProperty rec $
  QCU.withSize $ \n ->
    let dl = unDynFormula (runDL initialAnnotatedState d) n
    in QC.forAllShrinkBlind (QC.Smart 0 <$> QC.sized (generateDLTest dl)) (const []) $ \(QC.Smart _ test) ->
         let items = caseItemsOf test
         in validDLTest test . applyMonitoring dl test $
              steppedProperty ps rec (Just (n, items)) webapiRunner (steppedBody rec stepper dl n items)

-- | 'propDLChosen' for a host that only waits: the drawn case's own moves,
-- each once @ahead@ returns.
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
propDLStepped rec ps webapiRunner ahead = propDLChosen rec ps webapiRunner (waiting ahead)

-- | 'Test.WebApi.DynamicLogic.replayCasesDL' on the step loop, a decision
-- taken before each move: each regression case played once against the
-- program as it is now, one step at a time, the stepper asked before each
-- of its moves with the case's own move ahead; how it fared noted in the
-- recorder as that one notes it. A case the program no longer plays is
-- noted as such, with why, before any of it is played.
replayCasesChosen :: forall c xstate apps e s.
  ( DynLogicModel xstate
  , RunModel xstate IO
  , XActionError e ~ Error xstate IO
  , Typeable e
  , Show e
  , Reifies s (WebApiGlobalStateModel c xstate apps)
  ) => Recorder
  -> Proxy s
  -> (forall a. WebApiSessions apps a -> IO a)
  -> Stepper s c xstate apps
  -> DL (ApiState s c xstate apps) ()
  -> [CaseRecord]
  -> IO ()
replayCasesChosen rec ps webapiRunner stepper d kept = forM_ (zip [1 ..] kept) $ \(k, CaseRecord {size, items}) -> do
  let dl = unDynFormula (runDL initialAnnotatedState d) size
  case replayStepwise webApiReplayHooks dl items of
    Left why -> noteReplay rec ReplayRecord {caseNumber = k, replayOutcome = CantReplay, replayAt = Nothing, replayWhy = Just why, replaySteps = []}
    Right test -> do
      beginReplay rec k
      -- played once: a case that is discarded (a move that did not settle)
      -- is not drawn again, it is the same case
      res <- QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 1, QC.maxShrinks = 0, QC.maxDiscardRatio = 1, QC.chatty = False}
               (validDLTest test . applyMonitoring dl test $ steppedProperty ps rec Nothing webapiRunner (steppedBody rec stepper dl size items))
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

-- | 'replayCasesChosen' for a host that only waits: each case's own moves,
-- each once @ahead@ returns.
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
replayCasesStepped rec ps webapiRunner ahead = replayCasesChosen rec ps webapiRunner (waiting ahead)
