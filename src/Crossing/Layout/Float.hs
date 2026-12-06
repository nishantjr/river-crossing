module Crossing.Layout.Float (
    float, FloatMessages(..),
    toggleFloating, -- toggleFloatingWin
  ) where

import           Prelude hiding (Float, Floating)

import           Control.Arrow (first, second)
import           Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT)
import           Data.Typeable (Typeable)
import qualified Data.Map as M


import           Crossing.River

-- | Construct the floating layout.
float :: l x a -> Floating l x a
float l = Floating l M.empty

-- | Send a message toggling floating status for a window.
toggleFloating :: Rectangle -> WindowHandle -> SeatedT Crossing ()
toggleFloating r w = sendMessage $ ToggleFloat w r


data Floating l x a =
    Floating { sublayout :: l x a
             , floating :: M.Map a Rectangle
             }
deriving instance (Show a, Show (l x a)) => Show (Floating l x a)

data FloatMessages a = Float a Rectangle
                     | Sink a
                     | ToggleFloat a Rectangle
instance (Typeable a) => Message (FloatMessages a)

instance (Ord a, Show a, Typeable a, Show (l x a), LayoutClass l x a, Monad x)
    => LayoutClass (Floating l) x a      where

    description l = "Floating (" ++ description l.sublayout ++ ")"

    doLayout l r ws = do
        let (fRects, rest) = partitionMaybe (flip M.lookup l.floating) ws
        (restRects, sublayout') <- doLayout l.sublayout r rest
        pure ( fRects ++ restRects
             , Floating <$> sublayout' <*> (Just l.floating)
             )

    onMessage l m | Just (Float a r) <- fromMessage m = pure $ Just $
        Floating l.sublayout (M.insert a r l.floating)
    onMessage l m | Just (Sink a) <- fromMessage m = pure $ Just $
        Floating l.sublayout (M.delete a l.floating)

    onMessage l m | Just (ToggleFloat a r) <- fromMessage m =
        if (M.member a l.floating) then onMessage l (SomeMessage $ Sink  a)
                                   else onMessage l (SomeMessage $ Float a r)

    onMessage l m = runMaybeT $
        Floating <$> (MaybeT $ onMessage l.sublayout m)
                 <*> (pure l.floating)

    onBroadcast l m = runMaybeT $
        Floating <$> (MaybeT $ onBroadcast l.sublayout m)
                 <*> (pure l.floating)

partitionMaybe :: (a -> Maybe b) -> [a] -> ([(a, b)], [a])
partitionMaybe f = loop
  where
    loop [] = ([], [])
    loop (a:as) = case f a of
      Just b  -> first  ((a, b) :) $ loop as
      Nothing -> second ( a     :) $ loop as

