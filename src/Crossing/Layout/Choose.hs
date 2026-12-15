module Crossing.Layout.Choose
    ( Choose(..), (|||), CLR(..), ChangeLayout(..),
  ) where

import           Crossing.River

import           Control.Monad
import           Data.Maybe


------------------------------------------------------------------------
-- LayoutClass selection manager
-- Layouts that transition between other layouts

-- | Messages to change the current layout.  Also see 'JumpToLayout'.
data ChangeLayout =
      FirstLayout | NextLayout | NextNoWrap
    | JumpToLayout String
      -- ^ A message to jump to a particular layout, specified by its description
      -- string. For example, if you want to jump directly to the 'Full' layout
      -- you can do
      --
      -- > sendMessage $ JumpToLayout "Full"

    deriving (Eq, Show)

instance Message ChangeLayout


-- | The layout choice combinator
(|||) :: l x a -> r x a -> Choose l r x a
(|||) = Choose CL
infixr 5 |||

-- | A layout that allows users to switch between various layout options.
data Choose l r x a = Choose CLR (l x a) (r x a) deriving (Read, Show)

-- | Choose the current sub-layout (left or right) in 'Choose'.
data CLR = CL | CR deriving (Read, Show, Eq)

-- | A small wrapper around onMessage, as it is tedious to write
-- SomeMessage repeatedly.
handle :: (LayoutClass l x a, Message m, Monad x) =>
    l x a -> m -> SeatHandle -> x (Maybe (l x a))
handle l m seat = onMessage l (SomeMessage m) seat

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

    onMessage lr m seat | Just NextLayout <- fromMessage m = do
        mlr' <- handle lr NextNoWrap seat
        maybe (handle lr FirstLayout seat) (return . Just) mlr'

    onMessage c@(Choose d l r) m seat | Just NextNoWrap <- fromMessage m =
        case d of
            CL -> do
                ml <- handle l NextNoWrap seat
                case ml of
                    Just _  -> choose c CL ml Nothing
                    Nothing -> choose c CR Nothing =<< handle r FirstLayout seat

            CR -> choose c CR Nothing =<< handle r NextNoWrap seat

    onMessage c@(Choose _ l _) m seat | Just FirstLayout <- fromMessage m =
        flip (choose c CL) Nothing =<< handle l FirstLayout seat

    onMessage c@(Choose d l r) m seat | Just (JumpToLayout desc) <- fromMessage m = do
        ml <- onMessage l m seat
        mr <- onMessage r m seat
        let md | desc == description (fromMaybe l ml) = CL
               | desc == description (fromMaybe r mr) = CR
               | otherwise = d
        choose c md ml mr

    onMessage c@(Choose d l r) m seat = do
        ml' <- case d of
                CL -> onMessage l m seat
                CR -> return Nothing
        mr' <- case d of
                CL -> return Nothing
                CR -> onMessage r m seat
        choose c d ml' mr'

    onBroadcast (Choose d l r) m = do
        ml' <- onBroadcast l m
        mr' <- onBroadcast r m
        pure $ case (ml', mr') of
                    (Nothing, Nothing) -> Nothing
                    (_,       _)       -> Just $ Choose d (fromMaybe l ml')
                                                          (fromMaybe r mr')
