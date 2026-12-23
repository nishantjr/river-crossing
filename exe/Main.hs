module Main (main) where

import           Control.Monad (void)
import           Data.Bits ((.|.))
import qualified Data.Map as M

import           Crossing.River
import           Crossing.Layout
import           Crossing.Layout.Core as Core
import           Crossing.Layout.Float (float, toggleFloating)
import           Crossing.Layout.Workspaces (shift, view, workspaces)
import qualified Crossing.Layout.I3 as I3
import           Crossing.Layout.Spacing
import           Crossing.Protocol
import           Crossing.XKB

main :: IO ()
main = crossing $ CrossingConfig {
                   layout = myLayout
                 , onNewWindow = I3.placeNearFocused
                 , onStartup =    shell "swaybg -c 123123"
                               >> shell "waybar"
                 , keyBindings
                 }
  where
    keyBindings = M.fromList
        [ ((_a_, xkb_key_t),     const $ shell "alacritty")
        , ((_a_, xkb_key_d),     const $ shell "bemenu-run")

        , ((_a_, xkb_key_h),     I3.focus       I3.Left)
        , ((_a_, xkb_key_j),     I3.focus       I3.Down)
        , ((_a_, xkb_key_k),     I3.focus       I3.Up)
        , ((_a_, xkb_key_l),     I3.focus       I3.Right)

        , ((_as, xkb_key_h),     I3.moveFocused I3.Left)
        , ((_as, xkb_key_j),     I3.moveFocused I3.Down)
        , ((_as, xkb_key_k),     I3.moveFocused I3.Up)
        , ((_as, xkb_key_l),     I3.moveFocused I3.Right)

        , ((cas, xkb_key_h),     I3.growFocused I3.Left)
        , ((cas, xkb_key_j),     I3.growFocused I3.Down)
        , ((cas, xkb_key_k),     I3.growFocused I3.Up)
        , ((cas, xkb_key_l),     I3.growFocused I3.Right)

        , ((_a_, xkb_key_f),     void . (sendMessage Core.NextLayout))
        , ((_as, xkb_key_f),     withFocused toggleInformFullscreen)

        , ((_a_, xkb_key_space), toggleFloating (Rectangle 0 0 100 100))

        , ((_a_, xkb_key_1),     view 1)
        , ((_a_, xkb_key_2),     view 2)
        , ((_a_, xkb_key_3),     view 3)

        , ((_as, xkb_key_1),     shift 1)
        , ((_as, xkb_key_2),     shift 2)
        , ((_as, xkb_key_3),     shift 3)
        ]
    __s = mod_shift
    _a_ = mod_mod1
    c__ = mod_ctrl
    _as = _a_ .|. __s
    cas = c__ .|. _a_ .|. __s
    myLayout = workspaces [1..3] $ (float tiled) ||| Core.full
    tiled   = spacingWithEdge 5 I3.emptyI3

