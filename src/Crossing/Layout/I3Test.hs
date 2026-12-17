module Crossing.Layout.I3Test (testTree) where

import           Prelude hiding (Left, Right)

import           Control.Monad.Identity
import           Test.Tasty
import           Test.Tasty.HUnit

import           Crossing.Layout
import           Crossing.Layout.I3

testTree :: TestTree
testTree = testGroup "Crossing.Layout.I3"
  [ updateLayoutTree
  , testGroup "move.left"    $ moveCases Left
  , testGroup "move.right"   $ moveCases Right
  , testGroup "move.up"      $ moveCases Up
  , testGroup "move.down"    $ moveCases Down
  ]


-- When doLayout is called, it may be called with a different set of windows
-- than previously expected. Make sure we display them somewhere.
updateLayoutTree :: TestTree
updateLayoutTree = testGroup "update-layout"
  [ tc "add-single-window"   $ treeFor (hs []) "1"          @?= hs (w "1")
  , tc "add-multi-window"    $ treeFor (hs []) "123"        @?= hs (w "123")
  , tc "add-multi-window-v"  $ treeFor (vs []) "123"        @?= vs (w "123")
  , tc "del-preserves-order" $ treeFor (vs (w "654321")) "123" @?= vs (w "321")
  , tc "del-nested"          $ treeFor (vs (w "123" ++ [whs $ w "654"])) "543"
                                    @?= vs [w' '3', whs (w "54")]
  ]
  where
    treeFor :: Tree Char -> [Char] -> Tree Char
    treeFor tree wins = (.unwrap) . runIdentity $ execLayoutT (doLayout r wins) (I3 tree)

    r = (Rectangle 0 0 600 900)

-- written for Left, then symmetries applied
moveCases :: Direction -> [TestTree]
moveCases dir = fmap (moveTest . forDir)
  [ ("at-top",          (Window '*'),          Nothing)
  , ("immediate",       (hs $ w "123*456"),    (jhs $ w "12*3456"))

  , ("into",            (hs $ wvs (w "123") : w "*456"),
                       (jhs $ wvs (w "*123") : w "456"))
  , ("past-end-create", (vs $ w "*123456"),
                       (jhs $ (w' '*'):[wvs $ w "123456"]))
  , ("past-end-stop",   (hs $ w "*123456"),
                       (jhs $ w "*123456"))
  , ("past-end",        (hs $ (w' 'x'):(whs $ w "*123456"):[w' 'y']),
                       (jhs $ (w "x*") ++ (whs $ w "123456"):[w' 'y']))
  , ("up-and-create",   (vs $ w "123*456"),
                       (jhs $ (w' '*'):[wvs $ w "123456"]))
  , ("up",              (hs $ (w' 'x'):(wvs $ w "123*456"):[w' 'y']),
                       (jhs $ (w "x*") ++ (wvs $ w "123456"):[w' 'y']))
  , ("up-three",        (hs $ (w' 'x'):(wvs [wvs [wvs $ w "123*456"]]):[w' 'y']),
                       (jhs $ (w "x*") ++ (wvs [wvs [wvs $ w "123456"]]):[w' 'y']))
  ]
  where
    moveTest (n, i , o) = tc n $ modifyAtLocMaybe '*' (move dir) i @?= o
    forDir (n, i, o) = case dir of
        Left  -> (n, i, o)
        Right -> (n, mirror i, fmap mirror o)
        Up    -> (n, transpose i,  fmap transpose o)
        Down    -> (n, transpose $ mirror i,  fmap (transpose . mirror) o)
    mirror :: Tree a -> Tree a -- along vertical axis
    mirror (Window a) = Window a
    mirror (Split o ts) = case o of
                          Horizontal -> Split o (reverse $ fmap (fmap mirror) ts)
                          Vertical   -> Split o (          fmap (fmap mirror) ts)
    transpose :: Tree a -> Tree a
    transpose (Window a) = Window a
    transpose (Split o ts) = Split (transpO o) (fmap (fmap transpose) ts)
    transpO Horizontal = Vertical
    transpO Vertical = Horizontal



-- Shorthand utilities
-- -------------------

w :: [Char] -> [Weighted (Tree Char)]
w = fmap w'

w' :: Char -> Weighted (Tree Char)
w' = (Weighted 1) . Window

hs, vs :: [Weighted (Tree a)] -> Tree a
vs = Split Vertical
hs= Split Horizontal

jhs, _jvs :: [Weighted (Tree a)] -> Maybe (Tree a)
jhs = Just . hs
_jvs = Just . vs

whs, wvs :: [Weighted (Tree a)] -> Weighted (Tree a)
wvs a = Weighted 1 (vs a)
whs a = Weighted 1 (hs a)

tc :: TestName -> Assertion -> TestTree
tc = testCase
