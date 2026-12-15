module Crossing.Layout.Choose
    ( Choose(..), (|||), CLR(..), ChangeLayout(..),
  ) where

import           Crossing.Layout

import           Control.Applicative
import           Control.Monad (guard)
import           Control.Monad.Trans.Maybe


------------------------------------------------------------------------
-- LayoutClass selection manager
-- Layouts that transition between other layouts

-- | Messages to change the current layout.  Also see 'JumpToLayout'.
data ChangeLayout =
      FirstLayout
    | NextNoWrap -- ^ Move rightwards without wrapping
    | NextLayout -- ^ Move rightwards with wrapping.
    | JumpToLayout String
      -- ^ A message to jump to a particular layout, specified by its description
      -- string. For example, if you want to jump directly to the 'Full' layout
      -- you can do
      --
      -- > sendMessage $ JumpToLayout "Full"

    deriving (Eq, Show)

instance Message ChangeLayout


-- | The layout choice combinator
(|||) :: l x a -> r x a -> Choose l r x a
(|||) = Choose CL
infixr 5 |||

-- | A layout that allows users to switch between various layout options.
data Choose l r x a = Choose CLR (l x a) (r x a) deriving (Read, Show)

-- | Choose the current sub-layout (left or right) in 'Choose'.
data CLR = CL | CR deriving (Read, Show, Eq)

-- | A small wrapper around onMessage, as it is tedious to write
-- SomeMessage repeatedly.
handle :: (LayoutClass l x a, Message m, Monad x) =>
    SeatHandle -> m -> LayoutT (l x a) (MaybeT x) ()
handle sh m = onMessage sh (SomeMessage m)

-- | Compare the original layout with the new one, and notify any newly hidden
-- layouts.
notifyHidden :: (LayoutClass l x w, LayoutClass r x w)
             => LayoutT (Choose l r x w) (MaybeT x) a
             -> LayoutT (Choose l r x w) (MaybeT x) a
notifyHidden act = do
    (Choose d _ _) <- getLayout
    a <- act
    (Choose d' _ _) <- getLayout
    case (d, d') of
        (CL, CR) -> left  (liftLayout $ onBroadcast $ SomeMessage Hide)
        (CR, CL) -> right (liftLayout $ onBroadcast $ SomeMessage Hide)
        _        -> pure ()
    pure a

left  :: Functor m => LayoutT (l x a) m q -> LayoutT (Choose l r x a) m q
left  = zoom (\(Choose _ l _) -> l) (\l (Choose s _ r) -> Choose s l r)
right :: Functor m => LayoutT (r x a) m q -> LayoutT (Choose l r x a) m q
right = zoom (\(Choose _ _ r) -> r) (\r (Choose s l _) -> Choose s l r)

instance (Monad x, LayoutClass l x a, LayoutClass r x a)
        => LayoutClass (Choose l r) x a where

    description (Choose CL l _) = description l
    description (Choose CR _ r) = description r

    doLayout r ws = getLayout >>= \case
        Choose CL _ _ -> left  (doLayout r ws)
        Choose CR _ _ -> right (doLayout r ws)

    onMessage sh m | Just NextLayout <- fromMessage m =
            handle sh NextNoWrap
        <|> handle sh FirstLayout

    onMessage sh m | Just NextNoWrap <- fromMessage m = notifyHidden $ getLayout >>= \case
        (Choose CL _ _) -> (left  $ handle sh NextNoWrap)       -- try moving next in a nested layout.
                       <|> (  setDir CR                         -- otherwise move to the right.
                           >> (optionally $                     -- If it is nested
                                right $ handle sh FirstLayout)  -- move to its first
                           )
        (Choose CR _ _) -> right $ handle sh NextNoWrap

    onMessage sh m | Just FirstLayout <- fromMessage m = notifyHidden $
           (left $ optionally $ handle sh FirstLayout) >> setDir CL

    onMessage sh m | Just (JumpToLayout desc) <- fromMessage m = notifyHidden $
         ((left  $ optionally (onMessage sh m) >> checkDesc desc) >> setDir CL)
     <|> ((right $ optionally (onMessage sh m) >> checkDesc desc) >> setDir CR)
      where
        checkDesc desc = getLayout >>= \l' -> guard (description l' /= desc)

    onMessage m sh = getLayout >>= \case
        Choose CL _ _ -> left (onMessage m sh)
        Choose CR _ _ -> right (onMessage m sh)


    onBroadcast m = do
        left $ onBroadcast m
        right $ onBroadcast m

setDir :: Monad m => CLR -> LayoutT (Choose l r x a) m ()
setDir dir = modifyLayout (\(Choose _ l r) -> Choose dir l r)
