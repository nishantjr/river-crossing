module Crossing.Layout.I3Test (testTree) where

import           Prelude hiding (Left, Right)

import           Control.Monad.Identity
import qualified Data.Maybe as Unsafe (fromJust)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Crossing.Layout
import           Crossing.Layout.I3

testTree :: TestTree
testTree = testGroup "Crossing.Layout.I3"
  [ tc "add-single-window"   $ treeFor (hs []) "1"          @?= hs (w "1")
  , tc "add-multi-window"    $ treeFor (hs []) "123"        @?= hs (w "123")
  , tc "add-multi-window-v"  $ treeFor (vs []) "123"        @?= vs (w "123")
  , tc "add-multi-window-t"  $ treeFor (ts []) "123"        @?= ts (w "123")
  , tc "del-preserves-order" $ treeFor (vs (w "654321")) "123" @?= vs (w "321")
  , tc "del-nested"          $ treeFor (vs (w "123" ++ [hs $ w "654"]))
                                                        "543" @?= vs [w' '3', hs (w "54")]

  , tc "move-at-top"         $ moveTest Left (w' '*')
                                         @?= (w' '*')

  , tc "move-immediate"      $ moveTest Left (hs $ w "123*456")
                                         @?= (hs $ w "12*3456")
  , tc "move-into"           $ moveTest Left (hs $ vs (w "123") : w "*456")
                                         @?= (hs $ vs (w "123*") : w "456")

  , tc "move-past-end-create"$ moveTest Left (vs $ w "*123456")
                                         @?= (hs $ (w' '*'):[vs $ w "123456"])
  , tc "move-past-end-stop"  $ moveTest Left (hs $ w "*123456")
                                         @?= (hs $ w "*123456")
  , tc "move-past-end"       $ moveTest Left (hs $ (w' 'x'):(hs $ w "*123456"):[w' 'y'])
                                         @?= (hs $ (w "x*") ++ (hs $ w "123456"):[w' 'y'])

  , tc "move-up-and-create"  $ moveTest Left (vs $ w "123*456")
                                         @?= (hs $ (w' '*'):[vs $ w "123456"])
  , tc "move-up"             $ moveTest Left (hs $ (w' 'x'):(vs $ w "123*456"):[w' 'y'])
                                         @?= (hs $ (w "x*") ++ (vs $ w "123456"):[w' 'y'])
  , tc "move-up-three"       $ moveTest Left (hs $ (w' 'x'):(vs [vs [vs $ w "123*456"]]):[w' 'y'])
                                         @?= (hs $ (w "x*") ++ (vs [vs [vs $ w "123456"]]):[w' 'y'])

  -- These will be implemented by symmetry, so don't need complex tests.
  , tc "move-right"      $ moveTest Right (hs $ w "123*456") @?= (hs $ w "1234*56")
  , tc "move-up"         $ moveTest Up (vs $ w "123*456")    @?= (vs $ w "12*3456")
  , tc "move-down"       $ moveTest Down (vs $ w "123*456")  @?= (vs $ w "1234*56")

  ]
  where

    treeFor :: Tree Identity Char -> [Char] -> Tree Identity Char
    treeFor tree wins = runIdentity $ execLayoutT (doLayout r wins) tree

    moveTest :: Direction -> Tree x Char -> Tree x Char
    moveTest d t = Unsafe.fromJust $ modifyWindowLoc '*' (move d) t

    w :: [Char] -> [Tree x Char]
    w = fmap Window

    w' :: Char -> Tree x Char
    w' = Window

    vs a = Split Vertical a
    hs a = Split Horizontal a
    ts a = Split Tabbed a

    -- Keep tests under 120 chars?
    tc = testCase
    r = (Rectangle 0 0 600 900)
