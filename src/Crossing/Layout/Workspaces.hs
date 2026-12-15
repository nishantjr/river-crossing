module Crossing.Layout.Workspaces (
        workspaces,
        view, shift, WorkspaceMessage(..)
    ) where

import           Control.Applicative
import           Control.Monad (guard)
import           Control.Monad.State
import           Control.Monad.Trans.Maybe (MaybeT(..))
import           Control.Monad.Extra (whenJust, whenJustM)
import qualified Data.Bimap as B
import           Data.List
import qualified Data.Map as M
import           Data.Maybe
import           Data.Typeable

import           Crossing.Layout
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

data WorkspaceMessage a
  = FocusOutput SeatHandle OutputHandle
  -- | View the tagged workspace on that output. If the workspace is already
  -- visible, do nothing.
  | WorkspaceForOutput OutputHandle Tag
  | MoveWindowToWorkspace a Tag
  | View Tag
  -- TODO: GreedyView?

deriving instance (Show a) => Show (WorkspaceMessage a)
instance (Typeable a) => Message (WorkspaceMessage a)

instance (Eq a, Show a, Typeable a, LayoutClass l x a, MonadCrossing x)
            => LayoutClass (Workspaces l) x a
  where

    description _ = "Workspaces"

    doLayout _r allWins = zoomVisible $ \oh -> do
            st <- liftCrossing get
            let mo = M.lookup oh st.outputs
                rect = fromMaybe (Rectangle 0 0 1920 1080) (mo >>= outputRect)
            (_, ws) <- getLayout
            zoomLayout $ doLayout rect (intersect ws.wins allWins)
      where
        zoomVisible f = do
            l <- getLayout
            zoomWorkspaces $ do
                (tag, _ws) <- getLayout
                case (B.lookupR tag l.outputs) of
                    Nothing -> pure []
                    Just oh -> f oh

    -- WindowManagement messages ----------------------------------------------
    onBroadcast m =
           whenJust (fromMessage m) handleBroadcast
        >> forwardBroadcast m

    -- Workspace Management ---------------------------------------------------
    onMessage sh m =     asum (onWorkspaceMessage <$> (fromMessage m))
                     <|> forwardFocused -- don't send to non-focused workspaces
                                        -- emulating XMonad's sendMessage.
      where
        onWorkspaceMessage :: WorkspaceMessage a ->
                LayoutT (Workspaces l x a) (MaybeT x) ()
        onWorkspaceMessage (FocusOutput s o) = getLayout >>= \l -> do
            guard (M.member s l.seats && B.member o l.outputs)
            putLayout $ l { seats = M.insert s (SeatInfo o M.empty) l.seats }
        onWorkspaceMessage (WorkspaceForOutput o t) = getLayout >>= \l -> do
            guard (M.member t l.workspaces && B.member o l.outputs)
            putLayout $ l { outputs = B.insert o t l.outputs } --- XXX
        onWorkspaceMessage (MoveWindowToWorkspace w t)  = getLayout >>= \l -> do
            guard (M.member t l.workspaces)
            putLayout $ l { workspaces = M.mapWithKey
                                (\t' ws -> ws { wins = if (t == t')
                                                       then w:(delete w ws.wins)
                                                       else delete w ws.wins
                                              }
                                ) l.workspaces
                          }
        onWorkspaceMessage (View t) = getLayout >>= \l -> do
            si <- guardJust (M.lookup sh l.seats)
            onWorkspaceMessage (WorkspaceForOutput si.handle t)
            -- If workspace was already assigned, o and o' may differ.
            l' <- getLayout
            o' <- guardJust (B.lookupR t l'.outputs)
            onWorkspaceMessage (FocusOutput sh o')

        forwardFocused = getLayout >>= \l -> do
            oh <- guardJust $ M.lookup sh l.seats >>= Just . (.handle)
            tag <- guardJust $ B.lookup oh l.outputs
            zoomTag tag $ toFirst $ onMessage sh m

zoomTag :: Monad m => Tag -> LayoutT (Maybe (l x a)) m () -> LayoutT (Workspaces l x a) m ()
zoomTag tag = zoom heat cool
  where
    heat l = M.lookup tag l.workspaces >>= Just . (.layout)

    cool Nothing l = l
    cool (Just sl) l = l { workspaces = M.adjust (\ws -> ws { layout = sl }) tag l.workspaces }


handleBroadcast :: forall l x a. (Eq a, Show a, Typeable a, MonadCrossing x, LayoutClass l x a) =>
    WindowMessages a -> LayoutT (Workspaces l x a) x ()
handleBroadcast (WindowCreated a) = do
    l <- getLayout
    mseat <- liftCrossing firstSeat
    -- Use the workspace of the current seat if it has an output,
    -- or the first output's workspace or else the first workspace.
    -- Otherwise, give up.
    mtag <- pure ((mseat >>= flip M.lookup l.seats >>= (Just . (.handle))
                         >>= flip B.lookup l.outputs)
                  <|> (listToMaybe $ B.elems l.outputs)
                  <|> (listToMaybe $ M.keys l.workspaces))
    -- ws <- hoistMaybe $ M.lookup tag l.workspaces
    whenJust mtag $ \tag ->
        putLayout $ l { workspaces = M.adjust
                                    (\ws -> ws { wins = a:ws.wins })
                                    tag
                                    l.workspaces
                     }
handleBroadcast (WindowDestroyed a) = modifyLayout $ \l ->
     l { workspaces = fmap deleteWin l.workspaces }
  where deleteWin ws = ws { wins = delete a ws.wins }

handleBroadcast (OutputCreated o) = modifyLayout $ \l ->
    case listToMaybe $ M.keys l.workspaces \\  B.elems l.outputs of
        Nothing -> l -- No workspaces left! Nothing we can do.
        Just unassigned -> l { outputs = B.insert o unassigned l.outputs }
handleBroadcast (OutputDestroyed o) = getLayout >>= \l ->
    putLayout $ l { outputs = B.delete o l.outputs
                  , unassignedSeats = [s | (s, oi') <- M.toList l.seats, o == oi'.handle]
                  }
handleBroadcast (SeatCreated s) = getLayout >>= \l -> do
    firstOutput <- listToMaybe . M.keys . (.outputs) <$> liftCrossing get
    case firstOutput of
        Just o  -> putLayout $ l { seats = M.insert s (SeatInfo o M.empty) l.seats }
        Nothing -> putLayout $ l { unassignedSeats = s:l.unassignedSeats }

handleBroadcast (SeatDestroyed s) = getLayout >>= \l ->
    putLayout $ l { seats = M.delete s l.seats
                  , unassignedSeats = delete s l.unassignedSeats
                  }

forwardBroadcast :: forall l x a. (Eq a, Show a, Typeable a, MonadCrossing x, LayoutClass l x a) =>
    SomeMessage -> LayoutT (Workspaces l x a) x ()
forwardBroadcast m = zoomWorkspaces $ zoomLayout $ onBroadcast m
  where

-- | Zoom into a (Tag, Workspace) pair from the Workspaces layout
zoomWorkspaces :: (Monoid r, Monad x) =>
    LayoutT (Tag, Workspace l x a) x r -> LayoutT (Workspaces l x a) x r
zoomWorkspaces f = zoom (M.toList. (.workspaces))
                        (\ws l -> l { workspaces = M.fromList ws }) (toAll f)

-- | Zoom into the sublayout from a (Tag, Workspace) pair
zoomLayout :: (Monoid r, Monad x) =>
    LayoutT (l x a) x r -> LayoutT (Tag, Workspace l x a) x r
zoomLayout f = (zoom ((.layout) . snd)
                                    (\sl (t,ws) -> (t,ws { layout = sl })) f)

view :: Tag -> SeatHandle -> Crossing ()
view t seat = sendMessage (View @WindowHandle t) seat

shift :: Tag -> SeatHandle -> Crossing ()
shift t seat = whenJustM (focusedWindow seat) $ \focused ->
            sendMessage (MoveWindowToWorkspace focused t) seat
