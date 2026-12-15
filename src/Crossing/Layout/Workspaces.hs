module Crossing.Layout.Workspaces (
        workspaces,
        view, shift, WorkspaceMessages(..)
    ) where

import           Control.Applicative
import           Control.Monad (forM)
import           Control.Monad.State
import           Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT, hoistMaybe)
import           Control.Monad.Extra (whenMaybe, whenJustM)
import qualified Data.Bimap as B
import           Data.List
import qualified Data.Map as M
import           Data.Maybe
import           Data.Traversable (forAccumM)
import           Data.Typeable

import           Crossing.River hiding (CrossingConfig(..), CrossingState(outputs, seats))
import qualified Crossing.River as State (CrossingState(..))

-- Partitions the list of windows, and assigns them to workspaces.
-- Each output is assigned a workspace. These are the 'visible' workspaces.

type Tag = Int

workspaces :: [Tag] -> l x a -> Workspaces l x a
workspaces tags l = Workspaces
    { seats = M.empty
    , outputs = B.empty
    , workspaces = M.fromList [(t,Workspace l []) | t <- tags]
    , unassignedSeats = []
    }

data Workspaces l x a = Workspaces
    { seats      :: M.Map SeatHandle (SeatInfo a)
    , outputs    :: B.Bimap OutputHandle Tag
    , workspaces :: M.Map Tag (Workspace l x a)
    , unassignedSeats :: [SeatHandle] -- seats that haven't been assigned an
    }
deriving instance (Show a, Show (l x a)) => Show (Workspaces l x a)

data SeatInfo a = SeatInfo { handle :: OutputHandle, focused :: M.Map Tag a }
deriving instance (Show a) => Show (SeatInfo a)

data Workspace l x a = Workspace { layout :: l x a
                                 , wins   :: [a]
                                 }
deriving instance (Show a, Show (l x a)) => Show (Workspace l x a)

data WorkspaceMessages a
  = FocusOutput SeatHandle OutputHandle
  -- | View the tagged workspace on that output. If the workspace is already
  -- visible, do nothing.
  | WorkspaceForOutput OutputHandle Tag
  | MoveWindowToWorkspace a Tag
  | View       Tag
  -- TODO: GreedyView?

deriving instance (Show a) => Show (WorkspaceMessages a)
instance (Typeable a) => Message (WorkspaceMessages a)

toWorkspaceMessage :: forall a. Message (WorkspaceMessages a)
    => SomeMessage -> Maybe (WorkspaceMessages a)
toWorkspaceMessage = fromMessage @(WorkspaceMessages a)

instance (Eq a, Show a, Typeable a, LayoutClass l x a, MonadCrossing x)
            => LayoutClass (Workspaces l) x a
  where

    description _ = "Workspaces"

    doLayout l _r wins = do
        ls <- forM (M.toList l.workspaces) eachWorkspace
        pure ( concatMap fst ls
             , Just $ l { workspaces = M.fromList (fmap snd ls) }
             )
      where
        -- workspace is visible
        eachWorkspace (tag, ws) | Just oh <- (B.lookupR tag l.outputs) = do
            st <- liftCrossing get
            let mo = M.lookup oh st.outputs
                rect = fromMaybe (Rectangle 0 0 1920 1080) (mo >>= outputRect)
            (rects, l') <- doLayout ws.layout rect (intersect ws.wins wins)
            pure (rects, (tag, ws { layout = (fromMaybe ws.layout l') }))
        -- workspace is hidden
        eachWorkspace (tag, ws) = pure ([], (tag, ws))

    -- WindowManagement messages ----------------------------------------------
    onBroadcast l m = do
        ml' <- handleBroadcast l m
        let l' = fromMaybe l ml'
        ml'' <- forwardBroadcast l' m
        pure $ ml'' <|> ml'

    -- Workspace Management ---------------------------------------------------
    onMessage l m _ | Just (FocusOutput s o) <- toWorkspaceMessage @a m =
        whenMaybe (M.member s l.seats && B.member o l.outputs) $
            pure $ l { seats = M.insert s (SeatInfo o M.empty) l.seats }
    onMessage l m _ | Just (WorkspaceForOutput o t) <- toWorkspaceMessage @a m =
        whenMaybe (M.member t l.workspaces && B.member o l.outputs) $
            pure $ l { outputs = B.insert o t l.outputs } --- XXX
    onMessage l m _ | Just (MoveWindowToWorkspace w t) <- toWorkspaceMessage @a m =
        whenMaybe (M.member t l.workspaces) $ pure $ l { workspaces =
            M.mapWithKey (\t' ws -> if (t == t') then ws { wins = w:(delete w ws.wins) }
                                                 else ws { wins = delete w ws.wins     }
                         ) l.workspaces }

    onMessage l m seat | Just (View t) <- toWorkspaceMessage @a m = runMaybeT $ do
        o <- hoistMaybe $ M.lookup seat l.seats >>= Just . (.handle)
        l' <- MaybeT (onMessage l (SomeMessage $ WorkspaceForOutput @a o t) seat)
        -- If workspace was already assigned, o and o' may differ.
        o' <- hoistMaybe $ B.lookupR t l'.outputs
        MaybeT $ onMessage l' (SomeMessage $ FocusOutput @a seat o') seat

    -- Fallback ---------------------------------------------------------------
    onMessage this m seat = runMaybeT $ do
        oh <- hoistMaybe $ M.lookup seat this.seats >>= Just . (.handle)
        tag <- hoistMaybe $ B.lookup oh this.outputs
        ws <- hoistMaybe $ M.lookup tag this.workspaces
        l' <- MaybeT $ onMessage ws.layout m seat -- XXX forward to other workspaces if not handled
        pure $ this { workspaces = M.insert tag (ws { layout = l'}) this.workspaces }


handleBroadcast :: forall l x a. (Eq a, Show a, Typeable a, MonadCrossing x, LayoutClass l x a) =>
    Workspaces l x a -> SomeMessage -> x (Maybe (Workspaces l x a))
handleBroadcast l m | Just (WindowCreated a) <- fromMessage m = runMaybeT $ do
    -- Use the workspace of the current seat if it has an output,
    -- or the first output's workspace or else the first workspace.
    mseat <- liftCrossing firstSeat
    tag <- hoistMaybe $   (mseat
                             >>= flip M.lookup l.seats >>= (Just . (.handle))
                             >>= flip B.lookup l.outputs)
                      <|> (listToMaybe $ B.elems l.outputs)
                      <|> (listToMaybe $ M.keys l.workspaces)
    ws <- hoistMaybe $ M.lookup tag l.workspaces
    pure l { workspaces = M.insert tag
                                   ws { wins = a:ws.wins }
                                   l.workspaces
           }
handleBroadcast l m | Just (WindowDestroyed a) <- fromMessage m =
    pure . Just $ l { workspaces = fmap (deleteWin a) l.workspaces }
  where
    deleteWin a ws = ws { wins = delete a ws.wins }
handleBroadcast l m | Just (OutputCreated o) <- fromMessage @(WindowMessages a) m = runMaybeT $ do
    unassigned <- hoistMaybe $ listToMaybe $
                       M.keys l.workspaces \\  B.elems l.outputs
    pure l { outputs = B.insert o unassigned l.outputs }
handleBroadcast l m | Just (OutputDestroyed o) <- fromMessage @(WindowMessages a) m = pure $ Just $
    l { outputs = B.delete o l.outputs
      , unassignedSeats = [s | (s, oi') <- M.toList l.seats, o == oi'.handle]
      }
handleBroadcast l m | Just (SeatCreated s) <- fromMessage @(WindowMessages a) m = do
    firstOutput <- listToMaybe . M.keys . (.outputs) <$> liftCrossing get
    case firstOutput of
        Just o  -> pure $ Just $ l { seats = M.insert s (SeatInfo o M.empty) l.seats }
        Nothing -> pure $ Just $ l { unassignedSeats = s:l.unassignedSeats }
handleBroadcast l m | Just (SeatDestroyed s) <- fromMessage @(WindowMessages a) m =
    pure $ Just $ l { seats = M.delete s l.seats
                    , unassignedSeats = delete s l.unassignedSeats
                    }
handleBroadcast _ _ = pure Nothing

forwardBroadcast :: forall l x a. (Eq a, Show a, Typeable a, MonadCrossing x, LayoutClass l x a) =>
    Workspaces l x a -> SomeMessage -> x (Maybe (Workspaces l x a))
forwardBroadcast l m = do
    (updated, workspaces') <-  forAccumM False l.workspaces $ \u w -> do
        ml' <- onBroadcast w.layout m
        case ml' of Nothing -> pure $ (u,    w)
                    Just l' -> pure $ (True, w { layout = l' })
    if updated then pure . Just $ l { workspaces = workspaces' }
               else pure Nothing


view :: Tag -> SeatHandle -> Crossing ()
view t seat = sendMessage (View @WindowHandle t) seat

shift :: Tag -> SeatHandle -> Crossing ()
shift t seat = whenJustM (focusedWindow seat) $ \focused ->
            sendMessage (MoveWindowToWorkspace focused t) seat
