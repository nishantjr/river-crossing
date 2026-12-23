{-# LANGUAGE TypeFamilies #-}

module Crossing.Layout.I3
  ( I3(..), emptyI3
  , Tree(..), Weighted(..)
  , Orientation(..) , Direction(..)
  , I3Message(..), GetNeighbourMessage(..)
  , focus, moveFocused, growFocused
  , placeNearFocused
 -- unit-testing
  , modifyAtLocMaybe
  , move
  )
  where

import           Prelude hiding (Left, Right)

import           Control.Applicative
import           Control.Monad.Extra
import           Control.Monad.Trans
import           Control.Monad.Trans.Maybe
import           Data.Foldable (toList, find)
import           Data.Kind
import           Data.Maybe
import           Data.Typeable

import           Crossing.Layout
import           Crossing.River (Crossing)
import qualified Crossing.River as River

-- Messages
-- --------

data I3Message a = Wrap   Orientation a        -- ^ Wrap a window in a new Split.
                                               --   This is called 'split' in i3/Sway
                 | Orient Orientation a        -- ^ Set the orientation of a window's containing split
                 | Move   Direction   a        -- ^ Move a window in a direction, taking it out of
                                               --   containing splits or pushing it into neighbouring
                                               --   ones.
                 | PlaceWindowAt a a           -- ^ Insert a window (first param) before
                                               --   the selected one (second param).
                 | Grow Direction Rational a


newtype I3 x a = I3 { unwrap :: Tree a }
deriving instance (Show a) => Show (I3 x a)
deriving instance (Eq a)   => Eq (I3 x a)

emptyI3 :: I3 x a
emptyI3 = I3 $ Split Horizontal []

moveFocused :: Direction -> SeatHandle -> Crossing ()
moveFocused d sh = do
    mf <- River.focusedWindow sh
    case mf of Just f -> void $ River.sendMessage (Move d f) sh
               Nothing -> pure ()

growFocused :: Direction -> SeatHandle -> Crossing ()
growFocused d sh = do
    mf <- River.focusedWindow sh
    case mf of Just f -> void $ River.sendMessage (Grow d (1 / 10) f) sh
               Nothing -> pure ()

placeNearFocused :: River.WindowHandle -> Crossing ()
placeNearFocused w = void $ runMaybeT $ do
    seat <- MaybeT River.firstSeat
    fwin <- MaybeT . River.focusedWindow $ seat
    lift $ River.sendMessage (PlaceWindowAt w fwin) seat

focus :: Direction -> SeatHandle -> Crossing ()
focus d sh = void $ runMaybeT $ do -- throws away typw
    f <- MaybeT $ River.focusedWindow sh
    mn <- MaybeT $ River.sendMessage (GetNeighbour d f) sh
    whenJust mn $ \n ->
      lift $ River.focusWindow n sh

type GetNeighbourMessage :: Type -> Type
data GetNeighbourMessage a = GetNeighbour Direction a
deriving instance (Show a) => Show (GetNeighbourMessage a)
instance (Typeable a) => Message (GetNeighbourMessage a) where
    type Reply (GetNeighbourMessage a) = Maybe a



-- Tree datastructure representing the layout.
-- -------------------------------------------

data Tree a = Split Orientation [Weighted (Tree a)]
            | Window             a
    deriving (Foldable, Functor)
deriving instance (Show a) => Show (Tree a)
deriving instance (Eq a)   => Eq (Tree a)

type Weight = Rational
data Weighted t = Weighted { weight :: Weight, tree :: t }
  deriving (Functor, Foldable, Traversable)
deriving instance (Show a) => Show (Weighted a)
deriving instance (Eq a)   => Eq (Weighted a)

weighted1 :: Tree a -> Weighted (Tree a)
weighted1 = Weighted 1

deleteWindows :: Eq a => [a] -> Tree a -> Tree a
deleteWindows ds (Window a)
  | elem a ds = Split Horizontal []
  | otherwise = Window a

deleteWindows ds (Split o ts) = Split o $ del ts
  where
    del = concatMap $ \n@(Weighted w c) -> case c of
      Window a | a `elem` ds -> []
      Window _               -> [n]
      Split x y              -> [Weighted w (Split x (del y))]


data Orientation = Horizontal | Vertical
    deriving (Show, Read, Eq)

deriving instance Show a => Show (I3Message a)
instance Typeable a => Message (I3Message a)

data Direction = Left | Right | Up | Down
    deriving (Show, Read, Eq)

toOrientation :: Direction -> Orientation
toOrientation Left  = Horizontal
toOrientation Right = Horizontal
toOrientation Up    = Vertical
toOrientation Down  = Vertical

isBefore :: Direction -> Bool
isBefore Left = True
isBefore Up  = True
isBefore _ = False

isAfter :: Direction -> Bool
isAfter = not . isBefore


-- Zipper for Tree; Left children are reversed.
-- --------------------------------------------

data Ctx a = SplitCtx { weight :: Weight -- weight of focused node
                      , orientation :: Orientation
                      , before :: [Weighted (Tree a)]
                      , after :: [Weighted (Tree a)]
                      }
deriving instance (Show a) => Show (Ctx a)
deriving instance (Eq a)   => Eq (Ctx a)

data Loc a = Loc { focus :: Tree a,  context :: [Ctx a] }
deriving instance (Show a) => Show (Loc a)
deriving instance (Eq a)   => Eq (Loc a)

toTree :: Loc a -> Tree a
toTree (Loc t []) = t
toTree (Loc t ((SplitCtx w o ls rs):ps)) =
    toTree $ Loc (Split o (reverse ls ++ ((Weighted w t):rs))) ps

top :: Tree a -> Loc a
top t = Loc t []

-- | All immediate children of a location, left to right.
children :: forall a. Loc a -> [Loc a]
children (Loc (Window _)   _)   = []
children (Loc (Split o ts) ctx) = go [] ts
  where
    go :: [Weighted (Tree a)] -> [Weighted (Tree a)] -> [Loc a]
    go _  []     = []
    go ls (wt@(Weighted w t):rs) = (Loc t $ (SplitCtx w o ls rs):ctx) : go (wt:ls) rs

-- | The location itself and all its descendants, in pre-order.
lineage :: Loc a -> [Loc a]
lineage loc = loc : concatMap lineage (children loc)

-- The first window at or below this location that satisfies the predicate.
findWindow :: (a -> Bool) -> Loc a -> Maybe (Loc a)
findWindow p = find matches . lineage
  where
    matches (Loc (Window a) _) = p a
    matches _                  = False

-- Layout implementation
-- ---------------------

instance (Eq a, Show a, Typeable a, Monad x) => LayoutClass I3 x a where
    description _ = "i3"
    doLayout r wins = zoomTree $    modifyLayoutMaybe replaceTree
                                 >> getLayout >>= pure . layoutTree r
     where
       replaceTree l =
           let known = toList l
               added = [w | w <- wins, not $ elem w known]
               addedWWins = fmap (weighted1 . Window) added
               removed = [w | w <- known, not $ elem w wins]
           in case (added, removed) of
             ([], []) -> Nothing
             _ -> Just $ deleteEmpty $ case (deleteWindows removed l) of
                  -- TODO: This deleteEmpty doesn't allow the user to set the roots orientation
                  -- when there are no windows.
                  Window   a -> Split Horizontal  $ addedWWins ++ [weighted1 $ Window a]
                  Split o as -> Split o           $ addedWWins ++ as

    onMessage _ m = (zoomTree $ handleM onI3Message m)
                <|> (zoomTree $ handleM onGetNeighbour m)
      where
        onI3Message :: I3Message a -> LayoutT (Tree a) (MaybeT x) ()
        onI3Message (Wrap o a)   = modifyLayoutMaybe $ modifyAtLocMaybe a (wrap o)
        onI3Message (Orient o a) = modifyLayoutMaybe $ modifyAtLocMaybe a (orient o)
        onI3Message (Move d a)   = modifyLayoutMaybe $ modifyAtLocMaybe a (move d)

        onI3Message (Grow d i a) = modifyLayoutMaybe $ modifyAtLocMaybe a (grow  d i)

        onI3Message (PlaceWindowAt win at) = modifyLayoutMaybe $ modifyAtLocMaybe at $ \cases
          (Loc f ((SplitCtx w o ls rs):ps)) -> Just $ Loc f $ (SplitCtx w o          (weighted1 (Window win):ls) rs):ps
          (Loc f [])                        -> Just $ Loc f $ (SplitCtx 1 Horizontal [weighted1 $ Window win]    []):[]

        onGetNeighbour (GetNeighbour d a) = getLayout >>= \t ->
            case (findWindow (== a) (top t)) of
                Just loc -> case (findOrientedContext (toOrientation d) loc.context) of
                             _ -> pure Nothing
                Nothing -> pure Nothing

zoomTree :: Functor m => LayoutT (Tree w) m a -> LayoutT (I3 x w) m a
zoomTree f = (zoom (\(I3 t) -> t) (\tree _ -> (I3 tree)) f)

modifyAtLocMaybe :: Eq a => a -> (Loc a -> Maybe (Loc a)) -> Tree a -> Maybe (Tree a)
modifyAtLocMaybe a f t =
    fmap toTree $ f =<< (findWindow (== a) (top t))

deleteEmpty :: Tree a -> Tree a
deleteEmpty = fromMaybe (Split Horizontal []) . go
  where
    go t@(Window _) = Just t
    go (Split o ts) =
        case mapMaybe (traverse go) ts of
            []  -> Nothing
            ts' -> Just (Split o ts')

wrap :: Orientation -> Loc a -> Maybe (Loc a)
wrap o (Loc t ctx) = Just $ Loc (Split o [weighted1 t]) ctx

orient :: Orientation -> Loc a -> Maybe (Loc a)
orient _ (Loc _ []) = Nothing -- Lonely window, nothing to orient
orient o (Loc t ((SplitCtx w _ ls rs):ps)) = Just $ Loc t $ (SplitCtx w o ls rs):ps

move :: Direction -> Loc a -> Maybe (Loc a)
move d (Loc t   (SplitCtx w o ls rs : ps))
    | toOrientation d == o, isBefore d, (l@(Weighted lw ln):ls') <- ls =
        case ln of Window _       -> Just $ Loc t $                           (SplitCtx w o ls' (l:rs)) : ps
                   (Split lo lws) -> Just $ Loc t $ (SplitCtx lw lo [] lws) : (SplitCtx w o ls' rs)     : ps
    | toOrientation d == o, isAfter  d, (r@(Weighted rw rn):rs') <- rs =
        case rn of Window _       -> Just $ Loc t $                           (SplitCtx w o (r:ls) rs') : ps
                   (Split ro rws) -> Just $ Loc t $ (SplitCtx rw ro [] rws) : (SplitCtx w o ls rs')     : ps

-- Even though we are in the correct orientation, we must go up since theres
-- no node in the right direction to swap with.
move d (Loc t (c@(SplitCtx _ o _ _) : ps)) | toOrientation d == o, _:_ <- ps
 =  fmap (Loc t) $ finalizeMove d $ replaceImmediateCtx (findOrientedContext (toOrientation d) ps)
  where
     replaceImmediateCtx (outer, inner) = (outer, c:inner)

move d (Loc t c) = Loc t <$> finalizeMove d (findOrientedContext (toOrientation d) c)

finalizeMove :: Direction -> ([Ctx a], [Ctx a]) -> Maybe [Ctx a]
finalizeMove d ctxpair = case ctxpair of
    -- There's no other window, so nowhere to go.
    ([], []) -> Nothing
    -- Couldn't find a parent context in the right orientation.
    -- Let's create one.
    ([], inner)
        -> if     (isBefore d)
           then   Just $ SplitCtx 1 (toOrientation d) [] (maybeToList $ collapse inner) : []
           else   Just $ SplitCtx 1 (toOrientation d) (maybeToList $ collapse inner) [] : []

    ((SplitCtx w o ls rs):ps, inner)
        -> if     (isBefore d)
           then   Just $ SplitCtx w o ls ((maybeToList $ collapse inner) ++ rs) : ps
           else   Just $ SplitCtx w o ((maybeToList $ collapse inner) ++ ls) rs : ps

  where
    -- collapse a split, removing the hole
    collapse [] = Nothing
    collapse ((SplitCtx w o' ls' rs'):ps)
           = Just $ (Weighted w) $ toTree $ Loc (Split o' ((reverse ls')++rs')) ps


grow :: forall a. Direction -> Rational -> Loc a -> Maybe (Loc a)
grow d amt loc = case outer of
    split@(SplitCtx w  _ (l:ls) _ ): ps | isBefore d
        -> let (w', lw') = updateWeights split w l.weight
           in Just $ loc { context = inner ++ split { weight=w', before=((l::Weighted (Tree a)){weight=lw'}:ls) }:ps }
    split@(SplitCtx w  _ _ (r:rs) ): ps | isAfter d
        -> let (w', rw') = updateWeights split w r.weight
           in Just $ loc { context = inner ++ split { weight=w', after=((r::Weighted (Tree a)){weight=rw'}:rs) }:ps }
    _ -> Nothing
  where
    (outer, inner) = findOrientedContext (toOrientation d) loc.context
    updateWeights split w1 w2 = (w1 + amt*tw, max (tw/20) (w2 - amt*tw))
      where tw = totalWeightCtx split

-- Look upwards until we find a split with the correct orientation.
-- TODO: A property test for this invariant would be nice.
--  forall o t. (c1, c2) = (findOrientedContext o c)
--           ===> toTree (t, c) == toTree (toTree (t, c1), c2)
--
findOrientedContext :: Orientation -> [Ctx a] -> ([Ctx a], [Ctx a])
findOrientedContext o ctx = go ctx []
  where
    go []                           inner              = ([], inner)
    go outer@((SplitCtx _  o' _ _):_)  inner | o == o' = (outer, inner)
    go       ((SplitCtx w' o' l r):c') inner           = go c' (inner ++ [SplitCtx w' o' l r])

layoutTree :: Rectangle -> Tree a -> [(a, Rectangle)]
layoutTree r (Window a)   = [(a, r)]
layoutTree _ (Split _ []) = [] -- pathological: div by 0, empty tabs
layoutTree r (Split o as)
     = concat $ zipWith layoutTree (fmap makeRect slices) (fmap (.tree) as)
  where
      (extent :: Rational, base :: Rational)
                     = case o of Horizontal -> (toR r.width,  toR r.x)
                                 Vertical   -> (toR r.height, toR r.y)

      wUpto = cumulativeWeights as
      wTotal = totalWeight as
      pos i = base + ((extent * (wUpto i)) / wTotal)
      slices :: [(Rational, Rational)] = [ (pos (i+1) - pos i, pos i) | i <- [0..] ]
      makeRect (wExtent :: Rational, wPos :: Rational) =
        case o of Horizontal -> r { x=ceiling wPos,  width=floor wExtent }
                  Vertical   -> r { y=ceiling wPos,  height=floor wExtent }

      toR = toRational

totalWeight :: [Weighted (Tree a)] -> Weight
totalWeight ts = cumulativeWeights ts (length ts)

totalWeightCtx :: Ctx a -> Weight
totalWeightCtx ctx = ctx.weight + (totalWeight $ ctx.before ++ ctx.after)

cumulativeWeights :: [Weighted (Tree a)] -> Int -> Weight
cumulativeWeights _      0 = 0
cumulativeWeights []     _ = error "index out of bounds."
cumulativeWeights (t:ts) i = t.weight + (cumulativeWeights ts (i-1))
