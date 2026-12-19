module Crossing.Layout.I3Test (testTree) where

import           Prelude hiding (Left, Right)

import           Control.Monad.Identity
import           Test.Tasty
import           Test.Tasty.HUnit

import           Crossing.Layout
import           Crossing.Layout.I3

testTree :: TestTree
testTree = testGroup "Crossing.Layout.I3"
  [ tc "add-single-window"   $ treeFor (hs []) "1"          @?= hs (w "1")
  , tc "add-multi-window"    $ treeFor (hs []) "123"        @?= hs (w "123")
  , tc "add-multi-window-v"  $ treeFor (vs []) "123"        @?= vs (w "123")
  , tc "add-multi-window-t"  $ treeFor (tb []) "123"        @?= tb (w "123")
  , tc "del-preserves-order" $ treeFor (vs (w "654321")) "123" @?= vs (w "321")
  , tc "del-nested"          $ treeFor (vs (w "123" ++ [hs $ w "654"]))
                                                        "543" @?= vs [w' '3', hs (w "54")]

  , testGroup "move.left"    $ moveCases Left
  , testGroup "move.right"   $ moveCases Right
  , testGroup "move.up"      $ moveCases Up
  , testGroup "move.down"    $ moveCases Down
  ]

  where
    moveCases dir = -- written for Left, then symmetries applied
        fmap (moveTest dir . forDir dir)
      [ ("at-top",          (w' '*'),              (w' '*'))
      , ("immediate",       (hs $ w "123*456"),    (hs $ w "12*3456"))

      , ("into",            (hs $ vs (w "123") : w "*456"),
                            (hs $ vs (w "*123") : w "456"))
      , ("past-end-create", (vs $ w "*123456"),
                            (hs $ (w' '*'):[vs $ w "123456"]))
      , ("past-end-stop",   (hs $ w "*123456"),
                            (hs $ w "*123456"))
      , ("past-end",        (hs $ (w' 'x'):(hs $ w "*123456"):[w' 'y']),
                            (hs $ (w "x*") ++ (hs $ w "123456"):[w' 'y']))
      , ("up-and-create",   (vs $ w "123*456"),
                            (hs $ (w' '*'):[vs $ w "123456"]))
      , ("up",              (hs $ (w' 'x'):(vs $ w "123*456"):[w' 'y']),
                            (hs $ (w "x*") ++ (vs $ w "123456"):[w' 'y']))
      , ("up-three",        (hs $ (w' 'x'):(vs [vs [vs $ w "123*456"]]):[w' 'y']),
                            (hs $ (w "x*") ++ (vs [vs [vs $ w "123456"]]):[w' 'y']))
      ]

    forDir dir (n, i, o) = case dir of
        Left  -> (n, i, o)
        Right -> (n, mirror i, mirror o)
        Up    -> (n, transpose i,  transpose o)
        Down    -> (n, transpose $ mirror i,  transpose $ mirror o)
    mirror :: Tree x a -> Tree x a -- along vertical axis
    mirror (Window a) = Window a
    mirror (Split o ts) = case o of
                          Horizontal -> Split o (reverse $ fmap mirror ts)
                          Vertical   -> Split o (          fmap mirror ts)
                          Tabbed     -> error "Stacked unimplemented."
    transpose :: Tree x a -> Tree x a
    transpose (Window a) = Window a
    transpose (Split o ts) = Split (transpO o) (map transpose ts)
    transpO Horizontal = Vertical
    transpO Vertical = Horizontal
    transpO Tabbed = error "Stacked unimplemented."
                         -- i3 treats a tabbed like a horizonal, in terms of
                         -- direction of movement. Transposition should give
                         -- a Stacked, which hasn't been implemented yet.

    -- moveTest :: Direction -> (String, Tree x Char, Tree x Char) -> _
    moveTest d (n, i , o) = tc n $ modifyWindowLoc '*' (move d) i @?= Just o


    treeFor :: Tree Identity Char -> [Char] -> Tree Identity Char
    treeFor tree wins = runIdentity $ execLayoutT (doLayout r wins) tree

    w :: [Char] -> [Tree x Char]
    w = fmap Window

    w' :: Char -> Tree x Char
    w' = Window

    vs a = Split Vertical a
    hs a = Split Horizontal a
    tb a = Split Tabbed a

    -- Keep tests under 120 chars?
    tc = testCase
    r = (Rectangle 0 0 600 900)
