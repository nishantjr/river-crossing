module Crossing.Layout.ChooseTest (testTree) where

import           Control.Monad (foldM)
import           Control.Monad.Identity
import           Control.Monad.Trans.Maybe (runMaybeT)
import           Data.List (unfoldr)
import           Foreign.Ptr (nullPtr)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Crossing.Layout
import           Crossing.Layout.Choose

testTree :: TestTree
testTree = testGroup "Crossing.Layout.Choose"
  [ testGroup "doLayout"
    [ tc "left"  $ laid ab               @?= ("12", (CL, ["layout"], []))
    , tc "right" $ laid (Choose CR a b)  @?= ("12", (CR, [], ["layout"]))
    ]
  , testGroup "NextLayout"
    [ tc "wraps"        $ take 4 (walk NextLayout ab)  @?= ["B", "A", "B", "A"]
    , tc "wraps-nested" $ take 4 (walk NextLayout abc) @?= ["B", "C", "A", "B"]
    ]
  , testGroup "NextNoWrap"
    [ tc "stops-at-end"        $ walk NextNoWrap ab  @?= ["B"]
    , tc "stops-at-end-nested" $ walk NextNoWrap abc @?= ["B", "C"]
    ]
  , testGroup "FirstLayout"
    [ tc "from-last"        $ desc (sends [NextNoWrap, FirstLayout] ab) @?= Just "A"
    , tc "from-last-nested" $ desc (sends [NextNoWrap, NextNoWrap, FirstLayout] abc)
                                                                         @?= Just "A"
    ]
  , testGroup "JumpToLayout"
    [ tc "forward"      $ desc (sends [JumpToLayout "B"] ab)  @?= Just "B"
    , tc "back"         $ desc (sends [NextNoWrap, JumpToLayout "A"] ab) @?= Just "A"
    , tc "nested"       $ desc (sends [JumpToLayout "C"] abc) @?= Just "C"
    , tc "unknown"      $ desc (sends [JumpToLayout "Z"] ab)  @?= Nothing
    ]
  , testGroup "Hide"
    [ tc "hides-previous"   $ fmap view (send NextNoWrap ab)  @?= Just (CR, ["hide"], [])
    , tc "not-if-unchanged" $ fmap view (send FirstLayout ab) @?= Just (CL, [], [])
    ]
  , testGroup "other-messages"
    [ tc "forwarded-to-selected" $ fmap view (send Ping ab)
                                        @?= Just (CL, ["ping"], [])
    , tc "not-to-hidden"         $ fmap view (send NextNoWrap ab >>= send Ping)
                                        @?= Just (CR, ["hide"], ["ping"])
    , tc "unhandled"             $ fmap view (send Pong ab) @?= Nothing
    ]
  , testGroup "onBroadcast"
    [ tc "reaches-both" $ view (runIdentity $ execLayoutT (onBroadcast Hide) ab)
                                @?= (CL, ["hide"], ["hide"])
    ]
  ]
  where
    tc = testCase

-- TODO: Extract this some of this code to a test library

-- A minimal leaf layout: a name, and a log of what it has been asked to do.
data Leaf x a = Leaf String [String] deriving Show

data Ping = Ping    -- handled by 'Leaf'
data Pong = Pong    -- handled by nobody
instance Message Ping
instance Message Pong

instance Monad x => LayoutClass Leaf x a where
    description (Leaf n _) = n
    doLayout r ws = logEvent "layout" >> pure [(w, r) | w <- ws]
    onMessage _ = handleM (\Ping -> liftLayout (logEvent "ping"))
    onBroadcast = handleB (\Hide -> logEvent "hide")

logEvent :: Monad x => String -> LayoutT (Leaf x a) x ()
logEvent e = modifyLayout $ \(Leaf n es) -> Leaf n (es ++ [e])

type SimpleChoose = Choose Leaf Leaf Identity Char
type NestedChoose = Choose Leaf (Choose Leaf Leaf) Identity Char

a, b, c :: Leaf Identity Char
a = Leaf "A" []; b = Leaf "B" []; c = Leaf "C" []

ab :: SimpleChoose
ab = a ||| b
abc :: NestedChoose
abc = a ||| (b ||| c)

-- Which side is selected, and what each side's log holds.
view :: SimpleChoose -> (CLR, [String], [String])
view (Choose d (Leaf _ l) (Leaf _ r)) = (d, l, r)

laid :: SimpleChoose -> ([Char], (CLR, [String], [String]))
laid l = (map fst (unwrap out), view l')
  where out = runIdentity $ (doLayout (Rectangle 0 0 10 10) "12").runLayoutT l
        l'  = case out of Changed _ s -> s; Unchanged _ -> l

send :: (Message m, LayoutClass l Identity Char)
     => m -> l Identity Char -> Maybe (l Identity Char)
send m = runIdentity . runMaybeT . execLayoutT (onMessage nullPtr m)

sends :: LayoutClass l Identity Char => [ChangeLayout] -> l Identity Char -> Maybe (l Identity Char)
sends ms l = foldM (flip send) l ms

desc :: LayoutClass l Identity Char => Maybe (l Identity Char) -> Maybe String
desc = fmap description

-- Descriptions after each successive message, until one is unhandled.
walk :: LayoutClass l Identity Char => ChangeLayout -> l Identity Char -> [String]
walk m = unfoldr (\l -> (\l' -> (description l', l')) <$> send m l)
