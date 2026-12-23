{-# LANGUAGE TypeFamilies #-}

module Crossing.Layout (
      Dimension, Dimensions(..), Position(..), Rectangle(..)

    , SeatHandle

    , Outcome(..), unwrap, whenChanged
    , Layout(..), LayoutClass(..), LayoutT(..)
    , execLayoutT
    , getLayout, putLayout, handleM, unhandled
    , handleB
    , modifyLayout, modifyLayoutMaybe
    , hoistLayoutT, liftLayout
    , optionally, guardJust
    , zoom, toAll, toFirst

    , Message(..), LayoutBroadcasts(..)
    , Broadcast
  ) where

-- TODO: This should be a parameter?
import           Crossing.Protocol (SeatHandle)

import           Control.Applicative
import           Control.Monad.Extra
import           Control.Monad.State
import           Control.Monad.Trans.Maybe (MaybeT(..))
import           Data.Foldable (toList)
import           Data.Int (Int32)
import           Data.Monoid (Any(..))
import           Data.Traversable (for, mapAccumL)
import           Data.Typeable

-- Dimensions and Positions
-- ========================

data Position = Position { x :: Int32, y :: Int32 }
    deriving (Eq, Read, Show)

type Dimension     = Int32
data Dimensions = Dimensions { width :: Dimension, height :: Dimension }
    deriving (Eq, Read, Show)

data Rectangle = Rectangle {
            x      :: !Int32,     y      :: !Int32,
            width  :: !Dimension, height :: !Dimension
        }
    deriving (Eq, Read, Show)


-- Layouts
-- =======

-- | Layout operations may update its current state. We allow indicting that no
-- change has happened by returning Nothing. This may allow optimizations.
-- This is not unlike (StateT (MaybeT ...) ...).
newtype LayoutT s x a = LayoutT { runLayoutT :: s -> x (Outcome s a) }

execLayoutT :: Monad x => LayoutT s x a -> s -> x s
execLayoutT l s = l.runLayoutT s >>= \cases
    (Unchanged _)  -> pure s
    (Changed _ s') -> pure s'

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

modifyLayoutMaybe :: Monad x => (s -> Maybe s) -> LayoutT s x ()
modifyLayoutMaybe f = getLayout >>= \s -> whenJust (f s) putLayout

modifyLayout :: Monad x => (s -> s) -> LayoutT s x ()
modifyLayout f = fmap f getLayout >>= putLayout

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
          -> LayoutT c (MaybeT m) a -> LayoutT p (MaybeT m) a
toFirstOf sub act = LayoutT $ \p -> asum
    [ (.runLayoutT) (zoom (const c) (\c' _ -> plug c') act) p | (c, plug) <- sub p ]

toFirst :: (Traversable t, Monad m)
        => LayoutT c (MaybeT m) a -> LayoutT (t c) (MaybeT m) a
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
    onMessage :: Message m => SeatHandle -> m -> LayoutT (l x a) (MaybeT x) (Reply m)
    onMessage _ _ = unhandled

    -- | Handle a broadcast, and in the case of combinators broadcast to all
    -- sublayouts. These may be initiated outside of a seat interaction,
    -- e.g. a window is closed, output is removed etc, and so does not have
    -- an associated seat.
    onBroadcast:: Broadcast m =>            m -> LayoutT (l x a) x          ()
    onBroadcast _ = pure ()

-- | An existential type that can hold any object that is in 'Read'
--   and 'LayoutClass'.
data Layout x a = forall l. (LayoutClass l x a) => Layout (l x a)

instance Monad x => LayoutClass Layout x a where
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

-- | User-extensible messages must be a member of this class.
class Typeable a => Message a where
    type Reply a
    type Reply a = ()

-- | onMessage is polymorphic in the message type. handle lets us
-- define a handler for a particular instance.
handleM :: forall m n f. (Message m, Message n, Alternative f)
       => (n -> f (Reply n)) -> m -> f (Reply m)
handleM g m = case eqT @m @n of
  Just Refl -> g m
  Nothing   -> empty

-- | onBroadcast is polymorphic in the message type. handle lets us
-- define a handler for a particular instance.
handleB :: forall m n f. (Broadcast m, Broadcast n, Monad f)
       => (n -> f ()) -> m -> f ()
handleB g m = case eqT @m @n of
  Just Refl -> g m
  Nothing   -> pure ()

unhandled :: Monad x => LayoutT s (MaybeT x) a
unhandled = lift empty


-- | Broadcasts must be a member of this class.
class Typeable a => Broadcast a

-- | 'LayoutBroadcasts' are core broadcasts that all layouts (especially stateful
-- layouts) should consider handling.
data LayoutBroadcasts = Hide  -- ^ sent when a layout becomes non-visible
    deriving Eq
instance Broadcast LayoutBroadcasts
