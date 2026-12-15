module Crossing.Layout.Tall
  ( Tall(..)
  , Resize(..), IncMasterN(..)
  , splitVertically, splitHorizontally
  , splitHorizontallyBy, splitVerticallyBy
  , tile
  ) where

import           Control.Arrow ((***))
import           Control.Applicative

import           Crossing.Layout
import           Crossing.Layout.Mirror


-- | Change the size of the master pane.
data Resize     = Shrink | Expand

-- | Increase the number of clients in the master pane.
newtype IncMasterN = IncMasterN Int

instance Message Resize
instance Message IncMasterN

-- | The builtin tiling mode of XMonad. Supports 'Shrink', 'Expand' and
-- 'IncMasterN'.
data Tall x a =
    Tall { nMaster :: !Int       -- ^ The default number of windows in the master pane (default: 1)
         , ratio   :: !Rational  -- ^ Default proportion of screen occupied by master pane (default: 1/2)
                                 -- TODO: should be capped [0..1]
         , delta   :: !Rational  -- ^ Percent of screen to increment by when resizing panes (default: 3/100)
         }
      deriving (Show, Read)

-- a nice pure layout, lots of properties for the layout, and its messages, in Properties.hs
instance Monad x => LayoutClass Tall x a where
    description _ = "Tall"

    doLayout r ws = getLayout >>= \cases
      l | l.ratio == 0 -> pure $ drop l.nMaster (layout l)
        | l.ratio == 1 -> pure $ take l.nMaster (layout l)
        | otherwise -> pure (layout l)
      where rs l = tile l.ratio r l.nMaster (length ws)
            layout l = zip ws (rs l)

    onMessage _ m =     asum (resize     <$> (fromMessage m))
                    <|> asum (incmastern <$> (fromMessage m))
      where
        resize Shrink             = modifyLayout $ \l -> l { ratio = max 0 $ l.ratio- l.delta }
        resize Expand             = modifyLayout $ \l -> l { ratio = min 1 $ l.ratio+ l.delta }
        incmastern (IncMasterN d) = modifyLayout $ \l -> l { nMaster = max 0 $ l.nMaster + d }

    onBroadcast _ = pure ()

-- | Compute the positions for windows using the default two-pane tiling
-- algorithm.
--
-- The screen is divided into two panes. All clients are
-- then partitioned between these two panes. One pane, the master, by
-- convention has the least number of windows in it.
tile
    :: Rational  -- ^ @frac@, what proportion of the screen to devote to the master area
    -> Rectangle -- ^ @r@, the rectangle representing the screen
    -> Int       -- ^ @nMaster@, the number of windows in the master pane
    -> Int       -- ^ @n@, the total number of windows to tile
    -> [Rectangle]
tile f r nMaster n = if n <= nMaster || nMaster == 0
    then splitVertically n r
    else splitVertically nMaster r1 ++ splitVertically (n-nMaster) r2 -- two columns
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


