module Crossing.Layout.Full (full) where

import           Crossing.River

import           Control.Applicative
import           Data.List (find)

-- | Simple fullscreen mode, tracking the focused window.
-- This differs from XMonad's implementation in that tracking of the focused
-- window happens in the Layout rather than through a StackSet provided by the
-- WM. We explicitly track the focus of the first Seat, and ignore all others.
full :: Full x a
full = Full Nothing

data Full x a = Full (Maybe a) deriving (Show, Read)

instance MonadCrossing x => LayoutClass Full x WindowHandle where
    description _ = "Full"

    doLayout (Full a) r ws = do
        focused <- liftCrossing firstSeatFocused
        let fullWin = (inWs focused) <|> (inWs a)
        case fullWin of
            Just f  -> pure ([(f, r)], Just (Full $ Just f))
            _       -> pure ([],       Just (Full Nothing))
      where
          inWs = find (flip elem ws)

    onBroadcast _ _ = pure Nothing
