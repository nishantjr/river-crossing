module Crossing.Layout.Choose
    ( Choose(..), (|||), CLR(..), ChangeLayout(..), JumpToLayout(..),
  ) where

import           Crossing.River

import           Control.Monad
import           Control.Monad.Trans
import           Data.Maybe


------------------------------------------------------------------------
-- LayoutClass selection manager
-- Layouts that transition between other layouts

-- | Messages to change the current layout.  Also see 'JumpToLayout'.
data ChangeLayout = FirstLayout | NextLayout deriving (Eq, Show)

instance Message ChangeLayout

-- | A message to jump to a particular layout, specified by its
-- description string.
--
-- The argument given to a 'JumpToLayout' message should be the
-- @description@ of the layout to be selected.  If you use
-- "XMonad.Hooks.DynamicLog" from @xmonad-contrib@, this is the name of
-- the layout displayed in your status bar.  Alternatively, you can use
-- GHCi to determine the proper name to use.  For example:
--
-- > $ ghci
-- > GHCi, version 6.8.2: http://www.haskell.org/ghc/  :? for help
-- > Loading package base ... linking ... done.
-- > :set prompt "> "    -- don't show loaded module names
-- > > :m +XMonad.Core   -- load the xmonad core
-- > > :m +XMonad.Layout.Grid  -- load whatever module you want to use
-- > > description Grid  -- find out what it's called
-- > "Grid"
--
-- As yet another (possibly easier) alternative, you can use the
-- "XMonad.Layout.Renamed" module (also in @xmonad-contrib@) to give
-- custom names to your layouts, and use those.
--
-- For example, if you want to jump directly to the 'Full' layout you
-- can do
--
-- > , ((modm .|. controlMask, xK_f), sendMessage $ JumpToLayout "Full")
--
newtype JumpToLayout = JumpToLayout String
instance Message JumpToLayout

-- | The layout choice combinator
(|||) :: l x a -> r x a -> Choose l r x a
(|||) = Choose CL
infixr 5 |||

-- | A layout that allows users to switch between various layout options.
data Choose l r x a = Choose CLR (l x a) (r x a) deriving (Read, Show)

-- | Choose the current sub-layout (left or right) in 'Choose'.
data CLR = CL | CR deriving (Read, Show, Eq)

data NextNoWrap = NextNoWrap deriving (Eq, Show)
instance Message NextNoWrap

-- | A small wrapper around onMessage, as it is tedious to write
-- SomeMessage repeatedly.
handle :: (LayoutClass l x a, Message m, Monad x) =>
    l x a -> m -> SeatedT x (Maybe (l x a))
handle l m = onMessage l (SomeMessage m)

-- | A smart constructor that takes some potential modifications, returns a
-- new structure if any fields have changed, and performs any necessary cleanup
-- on newly non-visible layouts.
choose :: (LayoutClass l x a, LayoutClass r x a, Monad x)
       => Choose l r x a -> CLR -> Maybe (l x a) -> Maybe (r x a)
            -> x (Maybe (Choose l r x a))
choose (Choose d _ _) d' Nothing Nothing | d == d' = return Nothing
choose (Choose d l r) d' ml mr = f lr
 where
    (l', r') = (fromMaybe l ml, fromMaybe r mr)
    lr       = case (d, d') of
                    (CL, CR) -> (hide l'  , return r')
                    (CR, CL) -> (return l', hide r'  )
                    (_ , _ ) -> (return l', return r')
    f (x,y)  = Just <$> liftM2 (Choose d') x y
    hide x   = fromMaybe x <$> onBroadcast x (SomeMessage Hide)

instance (Monad x, LayoutClass l x a, LayoutClass r x a)
        => LayoutClass (Choose l r) x a where

    description (Choose CL l _) = description l
    description (Choose CR _ r) = description r

    doLayout c@(Choose d l r) rect stack = do
        (rects, ml', mr') <- case d of
            CL -> do (rects, l') <- doLayout l rect stack
                     pure (rects, l', Nothing)
            CR -> do (rects, r') <- doLayout r rect stack
                     pure (rects, Nothing, r')
        c' <- choose c d ml' mr'
        pure (rects, c')

    onMessage lr m | Just NextLayout <- fromMessage m = do
        mlr' <- handle lr NextNoWrap
        maybe (handle lr FirstLayout) (return . Just) mlr'

    onMessage c@(Choose d l r) m | Just NextNoWrap <- fromMessage m =
        case d of
            CL -> do
                ml <- handle l NextNoWrap
                case ml of
                    Just _  -> lift $ choose c CL ml Nothing
                    Nothing -> lift . choose c CR Nothing =<< handle r FirstLayout

            CR -> lift . choose c CR Nothing =<< handle r NextNoWrap

    onMessage c@(Choose _ l _) m | Just FirstLayout <- fromMessage m =
        lift . flip (choose c CL) Nothing =<< handle l FirstLayout

    onMessage c@(Choose d l r) m | Just (JumpToLayout desc) <- fromMessage m = do
        ml <- onMessage l m
        mr <- onMessage r m
        let md | desc == description (fromMaybe l ml) = CL
               | desc == description (fromMaybe r mr) = CR
               | otherwise = d
        lift $ choose c md ml mr

    onMessage c@(Choose d l r) m = do
        ml' <- case d of
                CL -> onMessage l m
                CR -> return Nothing
        mr' <- case d of
                CL -> return Nothing
                CR -> onMessage r m
        lift $ choose c d ml' mr'

    onBroadcast (Choose d l r) m = do
        ml' <- onBroadcast l m
        mr' <- onBroadcast r m
        pure $ case (ml', mr') of
                    (Nothing, Nothing) -> Nothing
                    (_,       _)       -> Just $ Choose d (fromMaybe l ml')
                                                          (fromMaybe r mr')
