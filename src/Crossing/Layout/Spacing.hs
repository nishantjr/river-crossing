module Crossing.Layout.Spacing (spacingWithEdge) where

import           Control.Arrow (second)
import           Data.Int

import           Crossing.Layout

spacingWithEdge :: Int32 -> l x a -> SpacingWithEdge l x a
spacingWithEdge = SpacingWithEdge

data SpacingWithEdge l x a = SpacingWithEdge { amount :: Int32, sublayout :: l x a }
deriving instance (Show a, Show (l x a)) => Show (SpacingWithEdge l x a)
deriving instance (Eq   a, Eq   (l x a)) => Eq   (SpacingWithEdge l x a)

instance (Show a, LayoutClass l x a) => LayoutClass (SpacingWithEdge l) x a where
    description l = "SpacingWithEdge " ++ (show l.amount) ++ (description l.sublayout)

    doLayout rect wins = getLayout >>= \l -> do
        rects <- zoomSub $ doLayout (shrink (l.amount) rect) wins
        pure $ fmap (second $ shrink l.amount) rects

    onMessage sh m = zoomSub $ onMessage sh m
    onBroadcast = zoomSub . onBroadcast

zoomSub :: Functor m => LayoutT (l x a) m q -> LayoutT (SpacingWithEdge l x a) m q
zoomSub = zoom (.sublayout) (\sub sp -> sp{sublayout=sub})

shrink :: Int32 -> Rectangle -> Rectangle
shrink amt (Rectangle x y w h)
    = Rectangle (x+amt)
                (y+amt)
                (max 1 $ w-2*amt)
                (max 1 $ h-2*amt)
