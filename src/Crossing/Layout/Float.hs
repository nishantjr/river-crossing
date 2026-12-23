module Crossing.Layout.Float (
    float, FloatMessage(..),
    toggleFloating, toggleFloating'
  ) where

import           Prelude hiding (Float, Floating)

import           Control.Arrow (first, second)
import           Control.Applicative
import           Control.Monad (void)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT)
import           Data.Typeable (Typeable)
import qualified Data.Map as M

import           Crossing.Layout
import           Crossing.River (Crossing, focusedWindow, sendMessage)

-- | Construct the floating layout.
float :: l x a -> Floating l x a
float l = Floating l M.empty

-- | Send a message toggling floating status for the focused window.
toggleFloating :: Rectangle -> SeatHandle -> Crossing ()
toggleFloating r sh =  void $ runMaybeT $ do
    w <- MaybeT (focusedWindow sh)
    lift $ toggleFloating' r sh w

-- | Send a message toggling floating status for a window.
toggleFloating' :: Typeable a => Rectangle -> SeatHandle -> a -> Crossing ()
toggleFloating' r sh w = void $ sendMessage (ToggleFloat w r) sh


data Floating l x a =
    Floating { sublayout :: l x a
             , floating :: M.Map a Rectangle
             }
deriving instance (Show a, Show (l x a)) => Show (Floating l x a)

data FloatMessage a = Float a Rectangle
                    | Sink a
                    | ToggleFloat a Rectangle
instance (Typeable a) => Message (FloatMessage a)

instance (Ord a, Show a, Typeable a, Show (l x a), LayoutClass l x a, Monad x)
    => LayoutClass (Floating l) x a      where

    description l = "Floating (" ++ description l.sublayout ++ ")"

    doLayout r ws = getLayout >>= \l -> do
        let (fRects, rest) = partitionMaybe (flip M.lookup l.floating) ws
        restRects <- zoom' $ doLayout r rest
        pure (fRects ++ restRects)

    onMessage sh m = (handleM onFloatMessage m) <|> (zoom' $ onMessage sh m)
      where
        onFloatMessage (Float a r) =
            modifyLayout $ \l -> l{ floating = M.insert a r l.floating }
        onFloatMessage (Sink a) =
            modifyLayout $ \l -> l{ floating = M.delete a l.floating }
        onFloatMessage (ToggleFloat a r) = getLayout >>= \l ->
                if (M.member a l.floating)
                then onMessage sh (Sink  a)
                else onMessage sh (Float a r)

    onBroadcast m = zoom' $ onBroadcast m

zoom' :: Functor m => LayoutT (l x a) m q -> LayoutT (Floating l x a) m q
zoom' = zoom (.sublayout) (\s l  -> l{sublayout=s})


partitionMaybe :: (a -> Maybe b) -> [a] -> ([(a, b)], [a])
partitionMaybe f = loop
  where
    loop [] = ([], [])
    loop (a:as) = case f a of
      Just b  -> first  ((a, b) :) $ loop as
      Nothing -> second ( a     :) $ loop as

