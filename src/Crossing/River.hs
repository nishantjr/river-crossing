{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS -Wno-unused-top-binds #-} -- Record fields

module Crossing.River (
      crossing

    , Dimensions(..), Position(..), Rectangle(..)

    , Layout, LayoutClass(..), LayoutT(..), Outcome(..)
    , getLayout, putLayout, modifyLayout, unhandled
    , hoistLayoutT, liftLayout
    , optionally, guardJust
    , zoom, toAll, toFirst

    , Message, SomeMessage(..), LayoutMessages(..), fromMessage, sendMessage
    , WindowMessages(..)

    , Binding(..)
    , Output(..), OutputHandle, outputRect
    , Seat(..), SeatHandle
    , Window(..), WindowHandle

    , CrossingState(..) , CrossingConfig(..), Crossing, runCrossing
    , MonadCrossing, liftCrossing
    , shell

    , withFocused, focusedWindow
    , firstSeat, firstSeatFocused
    , focusWindow, focusNext, focusPrev

    , informFullscreen, informNotFullscreen, toggleInformFullscreen

  ) where

import           Prelude hiding (mod)

import           Crossing.Protocol
import           Crossing.XKB

import           Control.Applicative
import           Control.Monad (ap, forM_, void, when)
import           Control.Monad.State
import           Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT)
import           Control.Monad.Extra (fromMaybeM, whenJust, whenJustM, ifM)
import           Control.Monad.Trans.Reader (ask, runReaderT, ReaderT(..))
import           Data.Foldable (toList)
import           Data.Int (Int32)
import qualified Data.List as L
import           Data.List ((\\))
import           Data.Map (Map)
import qualified Data.Map as M
import           Data.Maybe (isNothing, fromMaybe, listToMaybe, mapMaybe)
import           Data.Monoid (Any(..))
import           Data.Traversable (for, mapAccumL)
import           Data.Typeable
import           Data.Word
import qualified System.Process as P



-- Dimensions and Positions
-- ========================

data Position = Position { x :: Int32, y :: Int32 }
    deriving (Eq, Read, Show)

-- XXX For some reason, River/Wayland dimensions are signed.
-- Document why this is.
type Dimension     = Int32
data Dimensions = Dimensions { width :: Dimension, height :: Dimension }
    deriving (Eq, Read, Show)

-- compatibility for XMonad
data Rectangle = Rectangle {
        rect_x      :: !Int32,
        rect_y      :: !Int32,
        rect_width  :: !Dimension,
        rect_height :: !Dimension
        }
    deriving (Eq, Read, Show)

-- Managing State
-- ==============

data Output = Output { handle :: OutputHandle
                     , wlOutput :: Maybe Word32
                     , position :: Maybe Position
                     , dimensions :: Maybe Dimensions
                     } deriving (Show)

data Window = Window { handle             :: WindowHandle
                     , node               :: RiverNode
                     , informedFullscreen :: Bool
                     } deriving (Show)

data Seat = Seat { handle :: SeatHandle
                 , focused :: Maybe WindowHandle
                 }
    deriving (Show)

data Binding = Binding { action :: Crossing () }

-- | Virtual workspace indices
type WorkspaceId = String


-- Cache of River's Window Management state
data CrossingState = CrossingState
        { windows  :: Map WindowHandle Window
        , outputs  :: Map OutputHandle Output
        , seats    :: Map SeatHandle   Seat
        , bindings :: Map RiverXKBBinding Binding

        -- Seats registered since last manage block.
        -- These are needed so that we can set up bindings.
        -- Setting up bindings in non-idempotent, so
        -- unlike in the case of window layouts, we can't
        -- just re-do everything from scratch and expect
        -- it to be ok.
        , newSeats :: [SeatHandle]

        , currLayout :: Layout Crossing WindowHandle
        }

-- Immutable configuration
data CrossingConfig l = CrossingConfig
        { layout       :: l Crossing WindowHandle
        , onStartup    :: Crossing ()
        , keyBindings  :: M.Map (Modifier,KeySym) (SeatHandle -> Crossing ())
        }

type Crossing = ReaderT (CrossingConfig Layout) (StateT CrossingState IO)

class Monad m => MonadCrossing m where
    liftCrossing :: Crossing a -> m a
instance {-# OVERLAPPING #-} MonadCrossing Crossing where
    liftCrossing m = m
instance {-# OVERLAPPABLE #-} (MonadTrans t, MonadCrossing m)
        => MonadCrossing (t m) where
    liftCrossing m = lift $ liftCrossing m

--- | Run the 'Crossing'' monad, given a chunk of 'Crossing' monad code, and an initial
--  state. Return the result, and final state
runCrossing :: CrossingConfig Layout -> CrossingState -> Crossing a -> IO (a, CrossingState)
runCrossing c st act = runStateT (runReaderT act c) st


-- Low-level handling of River events
-- ==================================

handleBinding :: Event -> Crossing (Maybe [Request])
handleBinding (XKBBindingPressed binding) = runMaybeT $
    do st <- get
       lift $ fromMaybe (unknownBinding binding) $ fmap (.action) $ M.lookup binding st.bindings
       pure []
  where
    unknownBinding b = do
        liftIO $ putStrLn $ "unknown binding: " ++ (show b)


handleBinding _ = pure Nothing

-- | Get a rectangle for a layout.
outputRect :: Output -> (Maybe Rectangle)
outputRect o =
    do dims <- o.dimensions
       pos <- o.position
       pure (Rectangle pos.x pos.y dims.width dims.height)


doLayoutAndUpdate :: Crossing [(WindowHandle, Rectangle)]
doLayoutAndUpdate = do
    st <- get
    -- We do not assign a rectangle. The outer layout will pick that up from
    -- the outputs. See Crossing.Layout.Workspaces for an example.
    let rect = (Rectangle 0 0 0 0)
    outcome <- (doLayout rect (M.keys st.windows)).runLayoutT st.currLayout
    whenChanged outcome $ \l' -> modify $ \st' -> st'{currLayout=l'}
    pure $ unwrap outcome

manageAndRender :: Event -> Crossing (Maybe [Request])
manageAndRender (WMManageStart wm) = do
    winRects <- doLayoutAndUpdate
    st <- get
    config <- ask
    let shown   = map WindowShow (map fst winRects)
        hidden  = map WindowHide (M.keys st.windows \\ (map fst winRects))
        dims    = map mkProposeDim winRects

    xkb <- liftIO getRiverXKBBindings
    binds <- mapM (uncurry $ bindSeat xkb)
                     [(o, (modifier,sym,act)) |
                         o <- st.newSeats,
                         ((modifier,sym),act) <- M.toList config.keyBindings
                     ]
    pure $ Just $ shown ++ hidden ++ dims ++ (concat binds) ++ [(WMManageFinish wm)]
  where
    mkProposeDim (win, (Rectangle _x _y w h))
        = (WindowProposeDimensions win w h)
    bindSeat :: RiverXKBBindings -> SeatHandle -> (Modifier, KeySym, SeatHandle -> Crossing ()) -> Crossing [Request]
    bindSeat xkb seat (modifier, sym, act) =
      do binding <- liftIO $ riverXKBGetBinding xkb seat sym modifier
         st <- get
         put st { bindings = M.insert binding (Binding $ act seat) st.bindings
                , newSeats = L.delete seat st.newSeats
                }
         liftIO $ riverXKBBindingAddEventListeners binding
         pure [(XKBBindingEnable binding)]

manageAndRender (WMRenderStart wm) = do
    st <- get
    winRects <- doLayoutAndUpdate
    let positions = mapMaybe (mkPositions st.windows) winRects
    pure $ Just $ positions ++ [ (WMRenderFinish wm) ]
  where
    mkPositions :: (M.Map WindowHandle Window) -> (WindowHandle, Rectangle)
            -> Maybe Request
    mkPositions wins (winHandle, (Rectangle x y _w _h)) =
        NodeSetPosition <$> (fmap (.node) (M.lookup winHandle wins))
                        <*> Just x
                        <*> Just y

manageAndRender _ = pure Nothing

cacheRiverState :: Event -> Crossing (Maybe [Request])
cacheRiverState (WMWindow _wm win) = runMaybeT $
    do st <- get
       let node = riverWindowGetNode win
       put $ st { windows = M.insert win (Window win node False) st.windows }
       -- Focus newly created window. This could be obtrusive--perhaps
       -- we want to this to happen for particular types of windows, or
       -- make it user configurable?
       forM_ (M.elems st.seats) $ \s -> do
          when (isNothing s.focused) (lift $ focusWindow win s.handle)
       lift $ broadcastMessage (WindowCreated win)
       pure []
cacheRiverState (WindowClosed win) = runMaybeT $
    do st <- get
       put $ st { windows = M.delete win st.windows }
       -- focus next window if closed window is currently focused.
       forM_ (M.elems st.seats) $ \s -> do
          when ((Just win) == s.focused) (lift $ focusNext s.handle)
       lift $ broadcastMessage (WindowDestroyed win)
       pure []

cacheRiverState (WMOutput _wm output) = runMaybeT $
    do st <- get
       put $ st { outputs = M.insert output (Output output Nothing Nothing Nothing) (st.outputs) }
       lift $ broadcastMessage (OutputCreated @WindowHandle output)
       pure []
cacheRiverState (OutputRemoved output) = runMaybeT $
    do st <- get
       put $ st { outputs = M.delete output st.outputs }
       lift $ broadcastMessage (OutputDestroyed @WindowHandle  output)
       pure []
cacheRiverState (OutputWlOutput output wl) = runMaybeT $
    do st <- get
       put $ st { outputs = M.adjust (\o -> o { wlOutput = Just wl}) output st.outputs }
       pure []
cacheRiverState (OutputPosition output x y) = runMaybeT $
    do st <- get
       put $ st { outputs = M.adjust (\o -> o { position = Just $ Position x y}) output st.outputs }
       pure []
cacheRiverState (OutputDimensions output width height) = runMaybeT $
    do st <- get
       put $ st { outputs = M.adjust (\o -> o { dimensions = Just $ Dimensions width height}) output st.outputs }
       pure []

cacheRiverState (WMSeat _wm seat) = runMaybeT $
    do st <- get
       put $ st { seats = M.insert seat (Seat seat Nothing) st.seats
                , newSeats = st.newSeats ++ [seat]
                }
       lift $ broadcastMessage (SeatCreated @WindowHandle seat)
       pure []
cacheRiverState (SeatRemoved seat) = runMaybeT $
    do st <- get
       put $ st { seats = M.delete seat st.seats }
       lift $ broadcastMessage (SeatDestroyed @WindowHandle seat)
       pure []

cacheRiverState _ = pure Nothing



-- Layouts
-- =======

-- | Layout operations may update its current state. We allow indicting that no
-- change has happened by returning Nothing. This may allow optimizations.
-- This is not unlike (StateT (MaybeT ...) ...).
--
newtype LayoutT s x a = LayoutT { runLayoutT :: s -> x (Outcome s a) }
data Outcome s a = Unchanged a | Changed a s
    deriving Functor

unwrap :: Outcome s a -> a
unwrap (Unchanged a) = a
unwrap (Changed a _) = a

whenChanged :: Monad m => Outcome s a -> (s -> m ()) -> m ()
whenChanged (Unchanged _) _ = pure ()
whenChanged (Changed _ s) f = f s

instance Functor x => Functor (LayoutT s x) where
    fmap f (LayoutT g) = LayoutT $ \s -> fmap (\case
        Unchanged a  -> Unchanged (f a)
        Changed a s' -> Changed (f a) s') (g s)

instance Monad m => Applicative (LayoutT s m) where
    pure a = LayoutT $ \_ -> pure (Unchanged a)
    (<*>) = ap

instance Monad m => Monad (LayoutT s m) where
    LayoutT m >>= f = LayoutT $ \s -> m s >>= \case
        Unchanged a -> (f a).runLayoutT s
        Changed a s1 -> (f a).runLayoutT s1 >>= \case
            Unchanged b  -> pure (Changed b s1)
            Changed b s2 -> pure (Changed b s2)

instance MonadTrans (LayoutT s) where
    lift m = LayoutT . const $  m >>= pure . Unchanged

instance Monad x => Alternative (LayoutT s (MaybeT x)) where
    empty = lift empty
    LayoutT a <|> LayoutT b = LayoutT $ \s -> a s <|> b s


getLayout :: Monad x => LayoutT s x s
getLayout = LayoutT $ \s -> pure (Unchanged s)

putLayout :: Monad x => s -> LayoutT s x ()
putLayout s = LayoutT $ \_ -> pure (Changed () s)

modifyLayout :: Monad x => (s -> s) -> LayoutT s x ()
modifyLayout f = fmap f getLayout >>= putLayout

unhandled :: Monad x => LayoutT s (MaybeT x) a
unhandled = lift empty

hoistLayoutT :: (forall b. m b -> n b) -> LayoutT s m a -> LayoutT s n a
hoistLayoutT nt (LayoutT f) = LayoutT $ \s -> nt (f s)

liftLayout :: Monad m => LayoutT s m a -> LayoutT s (MaybeT m) a
liftLayout = hoistLayoutT lift

optionally :: Alternative f => f () -> f ()
optionally act = act <|> pure ()

guardJust :: Alternative f => Maybe a -> f a
guardJust = maybe empty pure

-- c = context; p = plug
zoom :: Functor m => (c -> p) -> (p -> c -> c) -> LayoutT p m a -> LayoutT c m a
zoom heat cool (LayoutT f) = LayoutT $ \c -> fmap (\case
    Unchanged a -> Unchanged a
    Changed a p' -> Changed a (cool p' c)) (f (heat c))

toAll :: (Traversable t, Monad m, Monoid r)
      => LayoutT c m r -> LayoutT (t c) m r
toAll act = LayoutT $ \ts -> do
    steps <- for ts $ \c -> step c <$> act.runLayoutT c
    let r       = foldMap (\(_, r', _) -> r') steps
        changed = getAny (foldMap (\(_, _, ch) -> ch) steps)
    pure $ if changed
        then Changed   r (fmap (\(c', _, _) -> c') steps)
        else Unchanged r
  where
    step c (Unchanged r) = (c , r, Any False)
    step _ (Changed r c') = (c', r, Any True)

-- | Every element of a container paired with a function that puts a new
-- value back in its place.
holes :: Traversable t => t a -> [(a, a -> t a)]
holes ts = [ (x, \y -> fmap (\(j, z) -> if j == i then y else z) indexed)
           | (i, x) <- toList indexed ]
  where indexed = snd (mapAccumL (\i x -> (i + 1, (i :: Int, x))) 0 ts)

-- | Try the action on each of the given sub-states in order. The first one
-- that handles it wins, and only that one is updated. Unhandled if none do.
toFirstOf :: Monad m
          => (p -> [(c, c -> p)])
          -> LayoutT c (MaybeT m) () -> LayoutT p (MaybeT m) ()
toFirstOf sub act = LayoutT $ \p -> asum
    [ (.runLayoutT) (zoom (const c) (\c' _ -> plug c') act) p | (c, plug) <- sub p ]

toFirst :: (Traversable t, Monad m)
        => LayoutT c (MaybeT m) () -> LayoutT (t c) (MaybeT m) ()
toFirst = toFirstOf holes

-- | Implementations of the Layout class define how windows are arranged,
-- via 'doLayout'. Layouts may handle "messages" sent to them. These messages
-- allow a layout to update its state in response to user interaction or other
-- triggers.
--
-- Messages may be recieved in one of two contexts--messages sent in response
-- to a keyboard or mouse event initiated by a "seat". These messages carry
-- the initiating seat as an argument to 'onMessage'.
-- Layout combinators are exepected to propagate the message into sub-layouts,
-- prioritizing those in the path of the focused window, and then those visible,
-- until one hanndles it. Messages may also be "broadcast" sending propagating
-- through all sub-layouts.
--
-- Each 'LayoutClass' instance is parametric over a 'Monad'. This allows it to
-- request a context in which it may operate. For example, something akin to
-- XMonad's 'pureMessage' and 'pureLayout' may be achieved by requesting an
-- unconstrained layout. We may also request a Monad that meets the 'MonadIO'
-- constraint in case we which to have external side affects, or the
-- 'MonadCrossing' constraint if we which to access or affect the window managers
-- state beyong updating this layouts state.
--
class (Show (l x a), Typeable l, Monad x) => LayoutClass l x a    where
    description :: l x a -> String

    -- | Arrange the windows withing the layout.
    doLayout  :: Rectangle -> [a] -> LayoutT (l x a) x [(a, Rectangle)]

    -- | Handle a message. Returns Nothing if the message was not handled.
    --
    -- In the case of combinators, the message may be propated serially through
    -- each of its sublayouts.
    -- There are a few choices layout combinators have available to them:
    --
    -- - forward it to only the focused sublayout for the seat
    --   (as in Choose and Workspace (emulating the behaviour of XMonad's
    --   sendMessage/StackSet))
    -- - forward it to all visible sublayouts (as clones of XMonad's Combo/ComboP would)
    -- - forward to sub-layouts first along the "focused" path,
    --   then to other visible ones.  A combinator may decide the "focused"
    --   path by looking for the sublayout that manages the focused window
    --   for the seat provided.
    --
    -- In the future, we should provide a sensible rule of thumb for this
    -- choice.
    onMessage :: SeatHandle -> SomeMessage -> LayoutT (l x a) (MaybeT x) ()

    -- | Handle a message and, in the case of combinators broadcast to all
    -- sublayouts. These may be initiated outside of a seat interaction,
    -- e.g. a window is closed, output is removed etc.
    onBroadcast::              SomeMessage -> LayoutT (l x a) x          ()


-- | An existential type that can hold any object that is in 'Read'
--   and 'LayoutClass'.
data Layout x a = forall l. (LayoutClass l x a) => Layout (l x a)

instance Monad x => LayoutClass Layout x WindowHandle where
    description (Layout l) = description l
    doLayout r ws          = withLayout (doLayout r ws)
    onMessage sh m         = withLayout (onMessage sh m)
    onBroadcast m          = withLayout (onBroadcast m)

withLayout :: Monad m
  => (forall l. LayoutClass l x a => LayoutT (l x a) m r) -> LayoutT (Layout x a) m r
withLayout act = LayoutT $ \(Layout l) ->
    fmap repack (act.runLayoutT l)
  where
    repack (Unchanged r)  = Unchanged r
    repack (Changed r l') = Changed r (Layout l')

instance Show (Layout x a) where
    show (Layout l) = show l

-- | Based on ideas in /An Extensible Dynamically-Typed Hierarchy of
-- Exceptions/, Simon Marlow, 2006. Use extensible messages to the
-- 'onMessage' handler.
--
-- User-extensible messages must be a member of this class.
--
class Typeable a => Message a

-- |
-- A wrapped value of some type in the 'Message' class.
--
data SomeMessage = forall a. Message a => SomeMessage a

-- |
-- And now, unwrap a given, unknown 'Message' type, performing a (dynamic)
-- type check on the result.
--
fromMessage :: Message m => SomeMessage -> Maybe m
fromMessage (SomeMessage m) = cast m

-- | 'LayoutMessages' are core messages that all layouts (especially stateful
-- layouts) should consider handling.
data LayoutMessages = Hide  -- ^ sent when a layout becomes non-visible
    deriving Eq
instance Message LayoutMessages

-- | These book-keeping messages allow layouts such as Workspaces to keep
-- track of seats and outputs.

data WindowMessages a = WindowCreated a             | WindowDestroyed a
                      | SeatCreated SeatHandle      | SeatDestroyed SeatHandle
                      | OutputCreated OutputHandle  | OutputDestroyed OutputHandle
instance (Typeable a) => Message (WindowMessages a)


-- | Throw a message to the current 'LayoutClass' possibly modifying how we
-- layout the windows.
-- XXX force a ManageDirty?
-- We currently don't need to force a refresh, because River assumes we're
-- dirty after most events that trigger stuff.
sendMessage :: Message m => m -> SeatHandle -> Crossing ()
sendMessage m sh = do
    st <- liftCrossing $ get
    layout' <- runMaybeT $ (onMessage sh $ SomeMessage m).runLayoutT st.currLayout
    case layout' of
        Just (Changed () l') -> liftCrossing $ modify (\st' -> st'{currLayout=l'})
        _ -> pure ()

broadcastMessage :: Message m => m -> Crossing ()
broadcastMessage m = do
    st <- get
    outcome <- (onBroadcast $ SomeMessage m).runLayoutT st.currLayout
    case outcome of
        Changed _ l' -> (liftCrossing $ modify (\st' -> st'{currLayout=l'}))
        Unchanged _ -> pure ()
    pure ()
    -- We currently don't need to force a refresh, because River assumes we're
    -- dirty after most events that trigger stuff.


-- Main Loop
-- =========

-- | Entry point for the window manager.
crossing :: (LayoutClass l Crossing WindowHandle) => CrossingConfig l -> IO ()
crossing config
    = do Just display <- wlDisplayConnect -- TODO: This should print an
                                          -- error message.
         initEventQueue
         putStrLn "Connected to the Display."
         True <- awaitRegistry display -- This prints a log message internally,
                                       -- and isn't likely to happen except for
                                       -- defective window managers. So it is
                                       -- OK to rely on matching failure.
         riverWM <- getRiverWM
         riverWMAddEventListeners riverWM
         let config' = config{layout=(Layout config.layout)} :: CrossingConfig Layout
         void $ runCrossing
            config'
            (CrossingState{ windows=M.empty
                      , outputs=M.empty
                      , seats=M.empty
                      , bindings=M.empty
                      , newSeats=[]
                      , currLayout=config'.layout
                      })
            (config.onStartup >> eventLoop display)
  where
    eventLoop :: WlDisplay -> Crossing ()
    eventLoop display =
        do e <- liftIO $ next_event display
           case e of
             Nothing -> pure ()
             Just e' -> do liftIO $ putStrLn $ "Recieved Message: " ++ (show e')
                           requests <- fromMaybeM unhandledEvent
                                                  (onRiverEvent e')
                           _ <- liftIO $ mapM (sendRequest display) requests
                           eventLoop display
    onRiverEvent =      cacheRiverState
                   <||> manageAndRender
                   <||> handleBinding
    unhandledEvent
        = do liftIO $ putStrLn $ "unhandled."
             pure []

(<||>) ::    (Event -> Crossing (Maybe [Request]))
          -> (Event -> Crossing (Maybe [Request]))
          ->  Event -> Crossing (Maybe [Request])
(<||>) h1 h2 e = do r1 <- h1 e
                    case r1 of Nothing  -> h2 e
                               Just _   -> pure r1


-- High-level Operations
-- =====================

shell :: String -> Crossing ()
shell cmd = liftIO $ do _ <- P.createProcess $ P.shell cmd
                        pure ()

-- focus
-- -----

withFocused :: (WindowHandle -> Crossing ()) -> SeatHandle -> Crossing ()
withFocused f seat = whenJustM (focusedWindow seat) $ \w -> f w

-- | Set the focused window for a seat
focusWindow :: WindowHandle -> SeatHandle -> Crossing ()
focusWindow w s = do
    st <- get
    put st{seats=M.adjust (\seat -> seat{focused=Just w}) s st.seats}
    liftIO $ _river_window_v1_focus_window s w

-- | Focus the next window in the window list.
-- Note that this uses the window managers internal list of windows.
-- This is a fairly arbitrary ordering--it doesn't take into account outputs,
-- and includes windows that are hidden etc.
focusNext :: SeatHandle -> Crossing ()
focusNext seat = do st <- get
                    focusNextInList (M.keys st.windows) seat

-- | Focus the previous window in the window list.
focusPrev :: SeatHandle -> Crossing ()
focusPrev seat = do st <- get
                    focusNextInList (reverse $ M.keys st.windows) seat

focusNextInList :: [WindowHandle] -> SeatHandle -> Crossing ()
focusNextInList ws seat = do
    mfw <- focusedWindow seat
    let mw = (mfw >>= (flip nextItem ws))
               <|> listToMaybe ws
    whenJust mw $ \w -> focusWindow w seat

focusedWindow :: SeatHandle -> Crossing (Maybe WindowHandle)
focusedWindow s = do
    st <- get
    pure $ M.lookup s st.seats >>= (.focused)


-- Inform fullscreen
-- -----------------

-- | Inform the client that it is fullscreen without actually making it
-- fullscreen. This is useful with a user wants the application to adjust
-- its UI to a more minimal version, hiding menus etc. e.g. VLC, Firefox.
informFullscreen :: WindowHandle -> Crossing ()
informFullscreen wh = do
    st <- get
    put st{windows=M.adjust (\w -> w{informedFullscreen=True}) wh st.windows}
    liftIO $ _river_window_v1_inform_fullscreen wh

-- | Inform the client that it is not fullscreen.
informNotFullscreen :: WindowHandle -> Crossing ()
informNotFullscreen wh = do
    st <- get
    put st{windows=M.adjust (\w -> w{informedFullscreen=False}) wh st.windows}
    liftIO $ _river_window_v1_inform_not_fullscreen wh

toggleInformFullscreen :: WindowHandle -> Crossing ()
toggleInformFullscreen w = void $ runMaybeT $
    ifM ((.informedFullscreen) <$> getWindow w)
        (lift $ informNotFullscreen w)
        (lift $ informFullscreen w)

-- Utilities
-- =========

-- | Get the next item in a list, wrapping at the end
nextItem :: Eq a => a -> [a] -> Maybe a
nextItem _ [] = Nothing
nextItem a lst@(x:xs) = lookup a (zip lst (xs ++ [x]))

-- | Get window from a handle
getWindow :: WindowHandle -> MaybeT Crossing Window
getWindow h = do st <- lift get
                 MaybeT $ pure $ M.lookup h st.windows

-- | Get the "first" seat. This is kinda arbitrary, but can be used when
-- there's no good way to chose a seat.
firstSeat :: Crossing (Maybe SeatHandle)
firstSeat = ((listToMaybe . M.keys . (.seats)) <$> get)

-- | Get the currently focused window.
firstSeatFocused :: Crossing (Maybe WindowHandle)
firstSeatFocused = runMaybeT $
    MaybeT firstSeat >>= (MaybeT . focusedWindow)

