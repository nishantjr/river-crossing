module Crossing.Layout.I3
  ( Tree(..)
  , Orientation(..)
  , emptyI3
  , I3Message(..)
  , Direction(..)
  , modifyWindowLoc
  , move
  )
  where

import           Prelude hiding (Left, Right)

import           Control.Monad.Extra (whenJust)
import           Control.Monad.Trans.Maybe (MaybeT(..))
import           Data.Foldable (asum, toList, find)
import           Data.Maybe (maybeToList)
import           Data.Typeable

import           Crossing.Layout

data Tree x a = Split Orientation [Tree x a]
              | Window             a
    deriving (Foldable, Functor)
deriving instance (Show a) => Show (Tree x a)
deriving instance (Eq a)   => Eq (Tree x a)

emptyI3 :: Tree x a
emptyI3 = Split Horizontal []

data Orientation = Horizontal | Vertical | Tabbed
    deriving (Show, Read, Eq)

data I3Message a = Wrap   Orientation a        -- ^ Wrap a window in a new Split.
                                               --   This is called 'split' in i3/Sway
                 | Orient Orientation a        -- ^ Set the orientation of a window's containing split
                 | Move   Direction   a        -- ^ Move a window in a direction, taking it out of
                                               --   containing splits or pushing it into neighbouring
                                               --   ones.
deriving instance Show a => Show (I3Message a)
instance Typeable a => Message (I3Message a)

data Direction = Left | Right | Up | Down
    deriving (Show, Read, Eq)

toOrientation :: Direction -> Orientation
toOrientation Left  = Horizontal
toOrientation Right = Horizontal
toOrientation Up    = Vertical
toOrientation Down  = Vertical

-- Zipper for Tree; Left children are reversed.

data Ctx x a = SplitCtx Orientation [Tree x a] [Tree x a]
deriving instance (Show a) => Show (Ctx x a)
deriving instance (Eq a)   => Eq (Ctx x a)

data Loc x a = Loc { focus :: Tree x a,  parents :: [Ctx x a] }
deriving instance (Show a) => Show (Loc x a)
deriving instance (Eq a)   => Eq (Loc x a)

toTree :: Loc x a -> Tree x a
toTree (Loc t []) = t
toTree (Loc t ((SplitCtx o ls rs):ps)) =
    toTree $ Loc (Split o (reverse ls ++ (t:rs))) ps

top :: Tree x a -> Loc x a
top t = Loc t []

-- | All immediate children of a location, left to right.
children :: Loc x a -> [Loc x a]
children (Loc (Window _)   _)   = []
children (Loc (Split o ts) ctx) = go [] ts
  where
    go _  []     = []
    go ls (t:rs) = (Loc t $ (SplitCtx o ls rs):ctx) : go (t:ls) rs

-- | The location itself and all its descendants, in pre-order.
lineage :: Loc x a -> [Loc x a]
lineage loc = loc : concatMap lineage (children loc)

-- The first window at or below this location that satisfies the predicate.
findWindow :: (a -> Bool) -> Loc x a -> Maybe (Loc x a)
findWindow p = find matches . lineage
  where
    matches (Loc (Window a) _) = p a
    matches _                  = False


instance (Eq a, Show a, Typeable a, Monad x) => LayoutClass Tree x a where
    description _ = "i3"
    doLayout r wins =    modifyLayout replaceTree
                     >> getLayout >>= pure . layoutTree r
     where
       replaceTree l =
           let known = toList l
               added = [w | w <- wins, not $ elem w known]
               addedWins = fmap Window added
               removed = [w | w <- known, not $ elem w wins]
           in case (deleteEmpty $ deleteWindows removed l) of
               Window   a -> Split Horizontal  $ addedWins ++ [Window a]
               Split o as -> Split o           $ addedWins ++ as

    onMessage _ m = asum (onI3Message <$> fromMessage m)
      where
        onI3Message :: I3Message a -> LayoutT (Tree x a) (MaybeT x) ()
        onI3Message (Wrap o a)   = modifyLayoutMaybe $ modifyWindowLoc a (wrap o)
        onI3Message (Orient o a) = modifyLayoutMaybe $ modifyWindowLoc a (orient o)
        onI3Message (Move d a)   = modifyLayoutMaybe $ modifyWindowLoc a (move d)

modifyLayoutMaybe :: Monad x => Show t => (t -> Maybe t) -> LayoutT t x ()
modifyLayoutMaybe f = getLayout >>= \t -> whenJust (f t) putLayout

-- TODO: Need to also delete containers that become empty due to deletion.
deleteEmpty :: Tree x a -> Tree x a
deleteEmpty t@(Window _) = t
deleteEmpty (Split orientation subtrees) = Split orientation $ del subtrees
  where
    del :: [Tree x a] -> [Tree x a]
    del []                 = []
    del ((Split _ []):ts)  =                      del ts
    del ((Split o ts'):ts) = (Split o $ del ts'):(del ts)
    del ((Window a):ts)    = (Window a)         :(del ts)

modifyWindowLoc :: Eq a => a -> (Loc x a -> Loc x a) -> Tree x a -> Maybe (Tree x a)
modifyWindowLoc a f t =
    toTree <$> fmap f (findWindow (== a) (top t))

wrap :: Orientation -> Loc x a -> Loc x a
wrap o (Loc t ctx) = Loc (Split o [t]) ctx

orient :: Orientation -> Loc x a -> Loc x a
orient _ (Loc t []) = Loc t [] -- should we wrap instead?
orient o (Loc t ((SplitCtx _ ls rs):ps)) = Loc t $ (SplitCtx o ls rs):ps

move :: Direction -> Loc x a -> Loc x a
move d (Loc t   (SplitCtx o ls rs : ps))
    | toOrientation d == o, isBefore d, (l:ls') <- ls =
        case l of Window _       -> Loc t $                        (SplitCtx o ls' (l:rs)) : ps
                  (Split o' ws)  -> Loc t $ (SplitCtx o'  [] ws) : (SplitCtx o ls' rs)     : ps
    | toOrientation d == o, isAfter  d, (r:rs') <- rs =
        case r of Window _       -> Loc t $                        (SplitCtx o (r:ls) rs') : ps
                  (Split o' ws)  -> Loc t $ (SplitCtx o'  [] ws) : (SplitCtx o ls rs')     : ps

-- Even though we are in the correct orientation, we must go up since theres
-- no node in the right direction to swap with.
move d (Loc t (c@(SplitCtx o _ _) : ps)) | toOrientation d == o, _:_ <- ps
     =  Loc t $ finalizeMove d $ replaceImmediateCtx (findOrientedContext (toOrientation d) ps)
  where
     replaceImmediateCtx (outer, inner) = (outer, c:inner)

move d (Loc t c) = Loc t $ finalizeMove d (findOrientedContext (toOrientation d) c)

finalizeMove :: Direction -> ([Ctx x a], [Ctx x a]) -> [Ctx x a]
finalizeMove d ctxpair = case ctxpair of
    -- There's no other window, so nowhere to go.
    ([], []) -> []
    -- Couldn't ngett find a parent context in the right orientation.
    -- Let's create one.
    ([], inner)
        -> if     (isBefore d)
           then   SplitCtx (toOrientation d) [] (maybeToList $ collapse inner) : []
           else   SplitCtx (toOrientation d) (maybeToList $ collapse inner) [] : []

    ((SplitCtx o ls rs):ps, inner)
        -> if     (isBefore d)
           then   SplitCtx o ls ((maybeToList $ collapse inner) ++ rs) : ps
           else   SplitCtx o ((maybeToList $ collapse inner) ++ ls) rs : ps

  where
    -- collapse a split, removing the hole
    collapse [] = Nothing
    collapse ((SplitCtx o' ls' rs'):ps)
           = Just $ toTree $ Loc (Split o' ((reverse ls')++rs')) ps

isBefore :: Direction -> Bool
isBefore Left = True
isBefore Up  = True
isBefore _ = False

isAfter :: Direction -> Bool
isAfter = not . isBefore


-- TODO: A property test for this invariant would be nice.
--  forall o t. (c1, c2) = (findOrientedContext o c)
--           ===> toTree (t, c) == toTree (toTree (t, c1), c2)
--
findOrientedContext :: Orientation -> [Ctx x a] -> ([Ctx x a], [Ctx x a])
findOrientedContext o ctx = go ctx []
  where
    go []                           inner           = ([], inner)
    go outer@((SplitCtx o' _ _):_)  inner | o == o' = (outer, inner)
    go       ((SplitCtx o' l r):c') inner           = go c' (inner ++ [SplitCtx o' l r])

layoutTree :: Rectangle -> Tree x a -> [(a, Rectangle)]
layoutTree r (Window a)             = [(a, r)]
layoutTree _ (Split _      [])      = [] -- pathological: div by 0, empty tabs
layoutTree r (Split Tabbed (a:_))   = layoutTree r a
layoutTree r (Split o as)
     = concat $ zipWith layoutTree (fmap makeRect slices) as
  where
      (extent, base) = case o of Horizontal -> (r.width, r.x)
                                 Vertical   -> (r.height, r.y)
      n = fromIntegral $ length as
      pos i = base + (i * extent) `div` n -- Round as late as possible.
      slices = [ (pos (i+1) - pos i, pos i) | i <- [0..] ]
      makeRect (wExtent, wPos) =
        case o of Horizontal -> r { x=wPos,  width=wExtent }
                  Vertical   -> r { y=wPos,  height=wExtent }

deleteWindows :: Eq a => [a] -> Tree x a -> Tree x a
deleteWindows ds (Window a)   = if elem a ds then (Split Horizontal []) else Window a
deleteWindows ds (Split o ts) = (Split o $ del ts)
  where
    del []          = []
    del ((Window a):ts')
        | elem a ds =             del ts'
        | otherwise = (Window a):(del ts')
    del ((Split x y):ts') = (Split x (del y)):(del ts')
