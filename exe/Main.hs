module Main (main) where

import qualified Data.Map as M
import           Data.Bits ((.|.))

import           Crossing.River
import           Crossing.Layout
import           Crossing.Layout.Core as Core
import           Crossing.Layout.Float (float, toggleFloating)
import           Crossing.Layout.Workspaces (shift, view, workspaces)
import           Crossing.Layout.I3 as I3
import           Crossing.Protocol (mod_mod1, mod_shift)
import           Crossing.XKB

main :: IO ()
main = crossing $ CrossingConfig {
                   layout = myLayout
                 , onStartup =    shell "swaybg -c 123123"
                               >> shell "waybar"
                 , keyBindings
                 }
  where
    keyBindings = M.fromList
        [ ((a_, xkb_key_t),     const $ shell "alacritty")
        , ((a_, xkb_key_d),     const $ shell "bemenu-run")

        , ((a_, xkb_key_j),     focusNext)
        , ((a_, xkb_key_k),     focusPrev)

        , ((as, xkb_key_h),     moveFocused I3.Left)
        , ((as, xkb_key_j),     moveFocused I3.Down)
        , ((as, xkb_key_k),     moveFocused I3.Up)
        , ((as, xkb_key_l),     moveFocused I3.Right)

        , ((a_, xkb_key_f),     sendMessage Core.NextLayout)
        , ((as, xkb_key_f),     withFocused toggleInformFullscreen)

        , ((a_, xkb_key_space), toggleFloating (Rectangle 0 0 100 100))

        , ((a_, xkb_key_1),     view 1)
        , ((a_, xkb_key_2),     view 2)
        , ((a_, xkb_key_3),     view 3)

        , ((as, xkb_key_1),     shift 1)
        , ((as, xkb_key_2),     shift 2)
        , ((as, xkb_key_3),     shift 3)
        ]
    _s = mod_shift
    a_ = mod_mod1
    as = a_ .|. _s
    myLayout = workspaces [1..3] $ (float tiled) ||| Core.full
    tiled   = I3.emptyI3

    moveFocused d sh = do
        mf <- focusedWindow sh
        case mf of Just f -> sendMessage (I3.Move @WindowHandle d f) sh
                   Nothing -> pure ()
