module Crossing.Layout.Tall
  ( Tall(..)
  , Resize(..), IncMasterN(..)
  , splitVertically, splitHorizontally
  , splitHorizontallyBy, splitVerticallyBy
  , tile
  ) where

import           Crossing.River
import           Crossing.Layout.Mirror

import           Control.Arrow ((***))
import           Control.Monad

-- | Change the size of the master pane.
data Resize     = Shrink | Expand

-- | Increase the number of clients in the master pane.
newtype IncMasterN = IncMasterN Int

instance Message Resize
instance Message IncMasterN

-- | The builtin tiling mode of XMonad. Supports 'Shrink', 'Expand' and
-- 'IncMasterN'.
data Tall x a =
    Tall { tallNMaster :: !Int               -- ^ The default number of windows in the master pane (default: 1)
         , tallRatioIncrement :: !Rational   -- ^ Percent of screen to increment by when resizing panes (default: 3/100)
         , tallRatio :: !Rational            -- ^ Default proportion of screen occupied by master pane (default: 1/2)
                                             -- TODO: should be capped [0..1] ..
         }
      deriving (Show, Read)

-- a nice pure layout, lots of properties for the layout, and its messages, in Properties.hs
instance Monad x => LayoutClass Tall x a where
    description _ = "Tall"

    doLayout (Tall nmaster _ frac) r ws
        | frac == 0 = pure $ (drop nmaster layout, Nothing)
        | frac == 1 = pure $ (take nmaster layout, Nothing)
        | otherwise = pure $ (layout,              Nothing)
      where rs = tile frac r nmaster (length ws)
            layout = zip ws rs

    onMessage (Tall nmaster delta frac) m =
        pure $ msum [ fmap resize     (fromMessage m)
                    , fmap incmastern (fromMessage m)
                    ]
      where resize Shrink             = Tall nmaster delta (max 0 $ frac-delta)
            resize Expand             = Tall nmaster delta (min 1 $ frac+delta)
            incmastern (IncMasterN d) = Tall (max 0 (nmaster+d)) delta frac

    onBroadcast _ _ = pure Nothing

-- | Compute the positions for windows using the default two-pane tiling
-- algorithm.
--
-- The screen is divided into two panes. All clients are
-- then partitioned between these two panes. One pane, the master, by
-- convention has the least number of windows in it.
tile
    :: Rational  -- ^ @frac@, what proportion of the screen to devote to the master area
    -> Rectangle -- ^ @r@, the rectangle representing the screen
    -> Int       -- ^ @nmaster@, the number of windows in the master pane
    -> Int       -- ^ @n@, the total number of windows to tile
    -> [Rectangle]
tile f r nmaster n = if n <= nmaster || nmaster == 0
    then splitVertically n r
    else splitVertically nmaster r1 ++ splitVertically (n-nmaster) r2 -- two columns
  where (r1,r2) = splitHorizontallyBy f r

--
-- Divide the screen vertically into n subrectangles
--
splitVertically, splitHorizontally :: Int -> Rectangle -> [Rectangle]
splitVertically n r | n < 2 = [r]
splitVertically n (Rectangle sx sy sw sh) = Rectangle sx sy sw smallh :
    splitVertically (n-1) (Rectangle sx (sy+fromIntegral smallh) sw (sh-smallh))
  where smallh = sh `div` fromIntegral n --hmm, this is a fold or map.

-- Not used in the core, but exported
splitHorizontally n = map mirrorRect . splitVertically n . mirrorRect

-- Divide the screen into two rectangles, using a rational to specify the ratio
splitHorizontallyBy, splitVerticallyBy :: RealFrac r => r -> Rectangle -> (Rectangle, Rectangle)
splitHorizontallyBy f (Rectangle sx sy sw sh) =
    ( Rectangle sx sy leftw sh
    , Rectangle (sx + fromIntegral leftw) sy (sw-fromIntegral leftw) sh)
  where leftw = floor $ fromIntegral sw * f

-- Not used in the core, but exported
splitVerticallyBy f = (mirrorRect *** mirrorRect) . splitHorizontallyBy f . mirrorRect


