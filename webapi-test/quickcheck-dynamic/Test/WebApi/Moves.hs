{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
-- | A scenario's moves, as DL (zenbridge #2714).
--
-- A move is one action by an actor. Its things are picked by the stage
-- they are predicted at ('pickAt'); then it begins (a step that performs
-- nothing), plays its own steps (calls, glue, draws: ordinary DL), and
-- ends ('MoveSettle'): the prediction moves on, the host settles what the
-- move caused and observes it, and the property's 'Judge' holds every
-- thing against the observation. A move that does not settle within its
-- budget is inconclusive.
--
-- > anyMoves 10
-- >   [ (3, send850)
-- >   , (1, do o <- pickAt "orders" "855 sent" (\_ _ -> True)
-- >            move Move { name = "replace850", picked = [(o, Just "850 arrives")], .. }) ]
--
-- Narrowing keeps or drops a move whole, and makes every shorter case
-- again from its picks through the program
-- ('Test.WebApi.Replay.narrowThroughProgram').
module Test.WebApi.Moves
  ( module Test.WebApi.Prediction
  , anyMoves
  , pickAt
  , forAllWritten
  , Move (..)
  , MoveBody (..)
  , move
  ) where

import           Control.Applicative (Alternative (..))
import           Control.Monad (void, when)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import           Data.Foldable (asum)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Aeson (Value, object, (.=))
import           Data.Typeable (Typeable)
import qualified Test.QuickCheck as QC
import           Test.QuickCheck.DynamicLogic (DL, action, exactlyQ, forAllQ, getModelStateDL, stopping, weight)
import           Test.QuickCheck.DynamicLogic.Quantify (withGenQ)
import           Test.QuickCheck.StateModel.Variables (HasNoVariables (..))
import           Test.QuickCheck.StateModel (Action, Any, StateModel, Var)
import           Test.WebApi.Case (Written (..))
import           Test.WebApi.Prediction
import           Test.WebApi.StateModel
import           Test.WebApi.Trace (StepInfo)

-- | Moves drawn one after another, @n@ on average (as 'Test.QuickCheck.DynamicLogic.anyActions'
-- draws actions), each by its weight among the moves allowed at that
-- point. A move that is not allowed now (its pick finds nothing) is
-- 'empty' and takes no share.
--
-- Each draw of a move opens with a pick of nothing (a unit): once a case
-- is past its size, quickcheck-dynamic prefers to stop, and drops only
-- the branches that open with a pick or a drawn action; a move that makes
-- a thing opens with a plain step, and without the pick the case would
-- run on to the step limit.
anyMoves :: Int -> [(Double, DL s ())] -> DL s ()
anyMoves n moves = loop
  where
    weighted = [ (w, m) | (w, m) <- moves, w > 0 ]
    total = sum (map fst weighted)
    loop = stopping <|> pure () <|> (aMove >> loop)
    aMove = do
      HasNoVariables () <- forAllQ (exactlyQ (HasNoVariables ()))
      asum [ weight (fromIntegral n * w / total) >> m | (w, m) <- weighted ]

-- | A value drawn by a quantifier that says where it was written
-- ("Test.WebApi.Case".'Written'; zenbridge #2920): @place@ the trail of
-- the rule that draws it, @from@ what it is drawn from as whoever shows it
-- is to read it, @allows@ whether a value is one this draw could have
-- produced. The generator, the quantifier's own test and its narrowing are
-- 'Test.QuickCheck.DynamicLogic.forAllNonVariableQ'\'s over
-- 'withGenQ': the same value under the same seed, kept in a case as that
-- one keeps it.
forAllWritten :: (Typeable a, Show a, Eq a) => [Text] -> Value -> (a -> Bool) -> QC.Gen a -> (a -> Bool) -> (a -> [a]) -> DL s a
forAllWritten place from allows gen isa shr =
  (\Written {drawn} -> drawn) <$> forAllQ (withGenQ (wr <$> gen) (\Written {drawn} -> isa drawn) (\Written {drawn} -> map wr (shr drawn)))
  where
    wr x = Written {place, from, allows, drawn = x}

-- | A thing of the track at the stage, among those the guard allows, by
-- position (a pick narrowing moves toward the oldest); 'empty' when there
-- is none. The guard sees the whole prediction.
--
-- The pick says where it was written (zenbridge #2920): @["thing", track,
-- stage]@, drawn from the things it chose among, each by its id in order
-- (@{"track", "stage", "things"}@), so whoever lists a move's ways can say
-- which thing each position is.
pickAt :: (StateModel xstate, Eq (Action xstate Text)) => Text -> Text -> (Prediction -> Thing -> Bool) -> DL (ApiState s c xstate apps) Thing
pickAt tr sg allowed = do
  ApiState {prediction} <- getModelStateDL
  case [ t | t <- thingsAt tr sg prediction, allowed prediction t ] of
    [] -> empty
    ts ->
      let n = length ts
          among i = i >= 0 && i < n
          from = object ["track" .= tr, "stage" .= sg, "things" .= [ k | Thing {thingId = ThingId k} <- ts ]]
      in (ts !!) <$> forAllWritten ["thing", tr, sg] from among (QC.choose (0, n - 1)) among (\i -> [0 .. i - 1])

-- | A move, as the layer above builds it once its things are picked. A
-- guard over several picks goes before it ('Control.Monad.guard'): once a
-- move has begun, it is played.
data Move s c xstate apps = Move
  { name :: Text
  , info :: StepInfo
    -- ^ where it was written, for the trace and for a regression case
  , picked :: [(Thing, Maybe Text)]
    -- ^ each thing it picked and where it sends it (none: it stays, and
    -- no answer moves it)
  , makes :: [(Text, Text)]
    -- ^ the track and stage of each thing it makes
  , body :: DL (ApiState s c xstate apps) MoveBody
    -- ^ its steps, and what they gave
  , tracks :: M.Map Text Track
  , judge :: Judge
  , budget :: Int
    -- ^ seconds the host may take to settle it
  }

-- | What a move's steps gave.
data MoveBody = MoveBody
  { values :: [AnyVal]
    -- ^ the values of the things it makes, one per 'makes'
  , labels :: Set.Set Text
    -- ^ what its draws said, onto every thing it touches
  , uses :: Set.Set (Any Var)
    -- ^ the variables those values refer to beyond their own ('Val's
    -- carry theirs), for a value the engine cannot look into
  }

-- | The move played: it begins, its steps, it ends.
move :: (StateModel xstate, Eq (Action xstate ())) => Move s c xstate apps -> DL (ApiState s c xstate apps) ()
move Move {..} = do
  void (action (mkWebApiAction (MoveBegin name info)))
  MoveBody {values, labels, uses} <- body
  when (length values /= length makes) $
    fail ("move " <> T.unpack name <> " makes " <> show (length makes) <> " things, and its steps gave " <> show (length values))
  void $ action $ mkWebApiAction $ MoveSettle MoveEnd
    { name
    , info
    , picked = [ (thingId, stage, to) | (Thing {thingId, stage}, to) <- picked ]
    , makes = zipWith (\(tr, sg) v -> (tr, sg, v)) makes values
    , labels
    , tracks
    , judge
    , budget
    , uses
    }
