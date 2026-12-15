module Crossing.Layout.Mirror (Mirror(..), mirrorRect)  where

import           Crossing.River

import           Control.Arrow ((***), second)
import           Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT)

-- | Mirror a layout, compute its 90 degree rotated form.
newtype Mirror l x a = Mirror (l x a) deriving (Show, Read)

instance LayoutClass l x a => LayoutClass (Mirror l) x a where
    description (Mirror l) = "Mirror "++ description l

    doLayout (Mirror l) r s
        = (map (second mirrorRect) *** fmap Mirror)
          `fmap` doLayout l (mirrorRect r) s

    onMessage (Mirror l) m seat = fmap (fmap Mirror) (onMessage l m seat)

    onBroadcast (Mirror l) m = runMaybeT $
        Mirror <$> (MaybeT $ onBroadcast l m)

-- | Mirror a rectangle along the diagonal.
mirrorRect :: Rectangle -> Rectangle
mirrorRect (Rectangle rx ry rw rh) = Rectangle ry rx rh rw
