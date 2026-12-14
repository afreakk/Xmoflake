{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Pixel-precise resizing for 'ResizableTall'.
--
-- 'Shrink'/'Expand' can only move the master split by the layout's fixed
-- @delta@ (2.5% of the screen here), which is far too coarse for lining a
-- window up exactly. 'FineTall' wraps a 'ResizableTall' and additionally
-- understands 'FineResize', which nudges the split by a single pixel of the
-- current screen. Every other message is passed straight through, so the
-- wrapped layout behaves exactly like the one it wraps.
module FineResize (FineResize (..), FineTall, fineResizable) where

import Data.Ratio ((%))
import XMonad
import XMonad.Layout.ResizableTile (ResizableTall (..))
import qualified XMonad.StackSet as W

data FineResize = FineShrink | FineExpand

instance Message FineResize

newtype FineTall a = FineTall (ResizableTall a)
  deriving (Show, Read)

fineResizable :: ResizableTall a -> FineTall a
fineResizable = FineTall

instance LayoutClass FineTall a where
  description (FineTall l) = description l

  runLayout ws r = do
    let FineTall l = W.layout ws
    (wrs, ml') <- runLayout ws {W.layout = l} r
    pure (wrs, FineTall <$> ml')

  handleMessage (FineTall l@(ResizableTall nmaster delta frac mfrac)) m =
    case fromMessage m of
      Nothing -> fmap FineTall <$> handleMessage l m
      Just msg -> do
        px <- onePixel
        let frac' = case msg of
              FineShrink -> max 0 (frac - px)
              FineExpand -> min 1 (frac + px)
        pure . Just . FineTall $ ResizableTall nmaster delta frac' mfrac

-- | One pixel of the focused screen, as a fraction of its width.
onePixel :: X Rational
onePixel = do
  r <- gets (screenRect . W.screenDetail . W.current . windowset)
  pure (1 % max 1 (fromIntegral (rect_width r)))
