module Crossing.Layout.Mirror (Mirror(..), mirrorRect)  where

import           Control.Arrow (second)

import           Crossing.Layout

-- | Mirror a layout, compute its 90 degree rotated form.
newtype Mirror l x a = Mirror { sublayout :: l x a } deriving (Show, Read)

instance LayoutClass l x a => LayoutClass (Mirror l) x a where
    description (Mirror l) = "Mirror "++ description l
    doLayout r ws = map (second mirrorRect) <$>
                        zoom' (doLayout (mirrorRect r) ws)
    onMessage sh m = zoom' $ onMessage sh m
    onBroadcast m = zoom' $ onBroadcast m

-- | Mirror a rectangle along the diagonal.
mirrorRect :: Rectangle -> Rectangle
mirrorRect (Rectangle rx ry rw rh) = Rectangle ry rx rh rw

zoom' :: Functor m => LayoutT (l x a) m q -> LayoutT (Mirror l x a) m q
zoom' = zoom (.sublayout) (\s l  -> l { sublayout = s })
