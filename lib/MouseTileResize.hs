{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Mouse-driven tile resizing for XMonad, split into two cooperating parts:
--
--   1. 'WeightedTall': a Tall-like layout that tracks per-window vertical
--      weights in both the master and slave columns, and accepts direct
--      split-ratio messages ('TileResizeMsg').
--   2. 'DividerModifier' ('mouseTileDividers'): a LayoutModifier that inspects
--      the final window rectangles produced by the inner layout (including
--      gaps, borders, and horizontal reflection) and places invisible
--      InputOnly X11 windows over the seams so dragging them resizes tiles.
module MouseTileResize
    ( WeightedTall
    , weightedTall
    , DividerModifier
    , mouseTileDividers
    ) where

import Control.Monad (when)
import Data.List (groupBy, sortOn)
import Data.Ratio ((%))
import qualified Graphics.X11 as X
import XMonad hiding (splitHorizontallyBy)
import XMonad.Layout.LayoutModifier
import qualified XMonad.StackSet as W
import XMonad.Util.XUtils (deleteWindow, fi, showWindow)

-- | Messages handled by 'WeightedTall' for direct mouse-driven resizing.
data TileResizeMsg
    = SetMasterFrac !Rational
    -- ^ Set the master/slave horizontal split ratio directly.
    | SetColPairSplit !(Maybe Bool) !Int !Rational
    -- ^ Set the split ratio between window @idx@ and @idx + 1@ within a column.
    --   @Just True@ = master column, @Just False@ = slave column,
    --   @Nothing@ = single-column fallback (master if @wtNMaster > 0@, else slave).

instance Message TileResizeMsg

-- | A variant of XMonad's 'Tall' layout where windows within each column have
--   independent vertical weights instead of equal heights.
data WeightedTall a = WeightedTall
    { wtNMaster       :: !Int        -- ^ Number of windows in the master column.
    , wtFracIncrement :: !Rational   -- ^ Step size for keyboard Shrink/Expand.
    , wtMasterFrac    :: !Rational   -- ^ Fraction of screen width given to master.
    , wtMasterWeights :: ![Rational] -- ^ Vertical weights for master windows (padded with 1s).
    , wtSlaveWeights  :: ![Rational] -- ^ Vertical weights for slave windows (padded with 1s).
    } deriving (Show, Read)

-- | Smart constructor matching 'Tall' arguments; starts with equal (empty) weights.
weightedTall :: Int -> Rational -> Rational -> WeightedTall a
weightedTall nm inc frac = WeightedTall nm inc frac [] []

instance LayoutClass WeightedTall a where
    pureLayout wt sr s =
        let ws = W.integrate s -- Stack order: master windows first, then slave windows.
            n  = length ws
            nm = wtNMaster wt
        in case n of
            0 -> []
            -- Single-column cases: everyone fits in master, or master count is 0.
            _ | n <= nm   -> zip ws (splitVerticallyByWeights n (wtMasterWeights wt) sr)
              | nm <= 0   -> zip ws (splitVerticallyByWeights n (wtSlaveWeights wt) sr)
              -- Two-column case: split horizontally first, then vertically by column weights.
              | otherwise ->
                  let (masterRect, slaveRect) = splitHorizontallyBy (wtMasterFrac wt) sr
                      masterRects = splitVerticallyByWeights nm (wtMasterWeights wt) masterRect
                      slaveRects  = splitVerticallyByWeights (n - nm) (wtSlaveWeights wt) slaveRect
                  in zip ws (masterRects ++ slaveRects)

    pureMessage wt m
        | Just Shrink <- fromMessage m =
            Just wt { wtMasterFrac = max 0 (wtMasterFrac wt - wtFracIncrement wt) }
        | Just Expand <- fromMessage m =
            Just wt { wtMasterFrac = min 1 (wtMasterFrac wt + wtFracIncrement wt) }
        | Just (IncMasterN d) <- fromMessage m =
            Just wt { wtNMaster = max 0 (wtNMaster wt + d) }
        | Just (SetMasterFrac f) <- fromMessage m =
            Just wt { wtMasterFrac = clampFrac f }
        | Just (SetColPairSplit mIsMaster idx p) <- fromMessage m =
            let p' = clampFrac p
                updateMaster = case mIsMaster of
                    Just b  -> b
                    Nothing -> wtNMaster wt > 0
            in Just $ if updateMaster
                then wt { wtMasterWeights = updatePairWeights idx p' (wtMasterWeights wt) }
                else wt { wtSlaveWeights  = updatePairWeights idx p' (wtSlaveWeights wt) }
        | otherwise = Nothing

    -- Report as "Tall" so bars/hooks see the familiar layout name.
    description _ = "Tall"

-- | Keep split ratios within [5%, 95%] so windows cannot collapse to zero size.
clampFrac :: Rational -> Rational
clampFrac = max (1 % 20) . min (19 % 20)

-- | Quantize weights to 1/10000 precision (minimum 1/10000).
--   Rapid mouse motion generates arbitrary Rationals whose denominators would
--   otherwise grow exponentially across drags and bloat serialized layout state.
quantizeWeight :: Rational -> Rational
quantizeWeight w = max 1 (round (w * 10000)) % 10000

-- | Update the weights of adjacent windows @(idx, idx + 1)@ so their relative
--   split becomes @p : (1 - p)@ while preserving their combined weight @a + b@.
--   Keeping @a + b@ constant ensures other windows in the column do not move.
updatePairWeights :: Int -> Rational -> [Rational] -> [Rational]
updatePairWeights idx p ws =
    -- Pad with default weight 1 up to idx + 2 so both elements of the pair exist.
    let padded = take (idx + 2) (ws ++ repeat 1) ++ drop (idx + 2) ws
        (before, rest) = splitAt idx padded
    in case rest of
        (a : b : after) ->
            let total = a + b
                a' = quantizeWeight (p * total)
                b' = quantizeWeight ((1 - p) * total)
            in before ++ (a' : b' : after)
        _ -> padded

-- | Split a rectangle into left and right halves using fraction @f@.
splitHorizontallyBy :: Rational -> Rectangle -> (Rectangle, Rectangle)
splitHorizontallyBy f (Rectangle sx sy sw sh) =
    let lw = floor (fromIntegral sw * f)
        leftRect  = Rectangle sx sy lw sh
        rightRect = Rectangle (sx + fi lw) sy (sw - lw) sh
    in (leftRect, rightRect)

-- | Partition a rectangle vertically among @k@ windows according to @weights@.
--   Computing Y boundaries from cumulative sums avoids rounding drift across rows.
splitVerticallyByWeights :: Int -> [Rational] -> Rectangle -> [Rectangle]
splitVerticallyByWeights k weights (Rectangle sx sy sw sh)
    | k <= 0    = []
    | otherwise =
        let ws    = take k (weights ++ repeat 1)
            total = sum ws
            cums  = scanl (+) 0 ws
            ys    = map (\c -> sy + fi (round (fromIntegral sh * c / total) :: Int)) cums
        in zipWith (\y0 y1 -> Rectangle sx y0 sw (max 1 (fi (y1 - y0)))) ys (drop 1 ys)

-- | Describes what a particular divider window resizes when dragged.
data DraggerAction
    = DragMaster !Bool !Position !Position
    -- ^ @(masterOnRight, outerLeft, outerRight)@ for the vertical column divider.
    | DragPair !(Maybe Bool) !Int !Position !Position
    -- ^ @(mIsMaster, pairIndex, pairTop, pairBot)@ for a horizontal row divider.
    deriving (Show, Read)

-- | Geometry, cursor shape, and drag action for one divider overlay window.
data DraggerSpec = DraggerSpec
    { dsRect   :: !Rectangle
    , dsCursor :: !X.Glyph
    , dsAction :: !DraggerAction
    }

-- | LayoutModifier state holding currently live InputOnly dragger windows
--   paired with their cursor glyph and drag action.
newtype DividerModifier a = DividerModifier [(Window, X.Glyph, DraggerAction)]
    deriving (Show, Read)

-- | Wrap an inner layout with invisible draggable dividers over tile seams.
mouseTileDividers :: l a -> ModifiedLayout DividerModifier l a
mouseTileDividers = ModifiedLayout (DividerModifier [])

instance LayoutModifier DividerModifier Window where
    -- Runs after the inner layout (including spacing/borders/reflection) has
    -- computed the real window rectangles @wrs@.
    redoLayout (DividerModifier oldDraggers) sr _ wrs = do
        let specs = buildDividerSpecs sr wrs
        newWins <- syncDraggers [(w, g) | (w, g, _) <- oldDraggers]
                                [(dsRect s, dsCursor s) | s <- specs]
        let draggerWrs = zip newWins (map dsRect specs)
            newState   = zipWith (\w s -> (w, dsCursor s, dsAction s)) newWins specs
        -- Prepend dragger windows so XMonad stacks them above tiled windows,
        -- allowing them to intercept clicks along the seams.
        return (draggerWrs ++ wrs, Just (DividerModifier newState))

    handleMess (DividerModifier draggers) mess
        | Just Hide             <- fromMessage mess = cleanup
        | Just ReleaseResources <- fromMessage mess = cleanup
        | Just ButtonEvent { ev_window = ew
                           , ev_event_type = et
                           , ev_button = eb
                           , ev_state = es
                           , ev_x_root = xr
                           , ev_y_root = yr
                           } <- fromMessage mess
        , et == buttonPress
        , eb == button1
        , Just (glyph, action) <- lookupDragger ew draggers = do
            m <- cleanMask es
            when (m == 0) $ do
                -- Ensure the clicked monitor/workspace is active so sendMessage
                -- reaches the layout that owns this divider.
                focusScreenAt (fromIntegral xr) (fromIntegral yr)
                dragWithCursor glyph (runDrag action)
            return Nothing
        | otherwise = return Nothing
      where
        cleanup = do
            mapM_ (\(w, _, _) -> deleteWindow w) draggers
            return $ Just (DividerModifier [])

lookupDragger :: Window -> [(Window, X.Glyph, DraggerAction)] -> Maybe (X.Glyph, DraggerAction)
lookupDragger ew = foldr (\(w, g, a) acc -> if w == ew then Just (g, a) else acc) Nothing

-- | Reuse existing dragger X11 windows when the sequence of cursor shapes
--   has not changed (e.g. mid-drag relayouts). Recreating them during a drag
--   would disrupt pointer/window state; otherwise destroy old ones and rebuild.
--   XMonad repositions reused windows from the rects returned by 'redoLayout'.
syncDraggers :: [(Window, X.Glyph)] -> [(Rectangle, X.Glyph)] -> X [Window]
syncDraggers oldWins desired
    | map snd oldWins == map snd desired = return (map fst oldWins)
    | otherwise = do
        mapM_ (deleteWindow . fst) oldWins
        mapM (uncurry (flip createDraggerWindow)) desired

-- | Create an invisible, unmanaged ('InputOnly', @override_redirect = True@)
--   X11 window over a divider strip, with the appropriate resize cursor set.
createDraggerWindow :: X.Glyph -> Rectangle -> X Window
createDraggerWindow cursorGlyph (Rectangle x y w h) = withDisplay $ \d -> do
    rw <- asks theRoot
    let screen   = X.defaultScreenOfDisplay d
        visual   = X.defaultVisualOfScreen screen
        attrmask = X.cWOverrideRedirect
    win <- io $ X.allocaSetWindowAttributes $ \attrs -> do
        X.set_override_redirect attrs True
        X.createWindow d rw x y (max 1 w) (max 1 h) 0 0 X.inputOnly visual attrmask attrs
    io $ do
        X.selectInput d win (X.exposureMask .|. X.buttonPressMask)
        cur <- X.createFontCursor d cursorGlyph
        X.defineCursor d win cur
        X.freeCursor d cur
    showWindow win
    return win

-- | Derive divider positions from the rendered window rectangles @wrs@.
--   Inspecting @wrs@ directly makes the dividers automatically respect outer
--   modifiers like 'Spacing', 'smartBorders', and 'reflectHoriz'.
buildDividerSpecs :: Rectangle -> [(Window, Rectangle)] -> [DraggerSpec]
buildDividerSpecs sr wrs
    | length wrs <= 1 = []
    | otherwise =
        -- Group tiled windows into vertical columns by identical (x, width).
        let cols = groupBy (\a b -> colKey a == colKey b)
                 $ sortOn (\(_, r) -> (rect_x r, rect_y r)) wrs
            -- The first window in wrs comes from W.integrate, so it is always
            -- a master window; check which column holds it to detect reflectHoriz.
            firstWin = fst (head wrs)
        in case cols of
            [singleCol] ->
                colDividers Nothing singleCol
            [leftCol, rightCol] ->
                let masterOnRight = firstWin `elem` map fst rightCol
                in verticalDivider masterOnRight sr leftCol rightCol
                    : colDividers (Just (not masterOnRight)) leftCol
                   ++ colDividers (Just masterOnRight) rightCol
            _ -> []
  where
    colKey (_, r) = (rect_x r, rect_width r)

-- | Build the vertical divider between the left and right columns.
verticalDivider :: Bool -> Rectangle -> [(Window, Rectangle)] -> [(Window, Rectangle)] -> DraggerSpec
verticalDivider masterOnRight sr leftCol rightCol =
    let lr = snd (head leftCol)
        rr = snd (head rightCol)
        leftRight  = rect_x lr + fi (rect_width lr)
        rightLeft  = rect_x rr
        gap        = max 0 (rightLeft - leftRight)
        halfGap    = gap `div` 2
        -- Extend outer bounds by half the inter-column gap so the computed
        -- split ratio matches the symmetric padding applied by Spacing.
        outerLeft  = rect_x lr - halfGap
        outerRight = rect_x rr + fi (rect_width rr) + halfGap
        midX       = (leftRight + rightLeft) `div` 2
        -- Ensure at least a 12px grab strip even when window gap is 0.
        hitW       = max 12 (fi gap + 4)
        topY       = minimum (map (rect_y . snd) (leftCol ++ rightCol))
        botY       = maximum (map (\(_, r) -> rect_y r + fi (rect_height r)) (leftCol ++ rightCol))
        draggerR   = sanitizeRect sr $ Rectangle (midX - fi (hitW `div` 2)) topY hitW (max 1 (fi (botY - topY)))
    in DraggerSpec draggerR X.xC_sb_h_double_arrow (DragMaster masterOnRight outerLeft outerRight)

-- | Build horizontal dividers between each adjacent pair of windows in a column.
colDividers :: Maybe Bool -> [(Window, Rectangle)] -> [DraggerSpec]
colDividers mIsMaster col =
    [ mkDiv idx (snd a) (snd b)
    | (idx, (a, b)) <- zip [0..] (zip col (drop 1 col))
    ]
  where
    mkDiv idx r0 r1 =
        let topBot   = rect_y r0 + fi (rect_height r0)
            botTop   = rect_y r1
            gapV     = max 0 (botTop - topBot)
            halfGapV = gapV `div` 2
            pairTop  = rect_y r0 - halfGapV
            pairBot  = rect_y r1 + fi (rect_height r1) + halfGapV
            midY     = (topBot + botTop) `div` 2
            hitH     = max 12 (fi gapV + 4)
            draggerR = Rectangle (rect_x r0) (midY - fi (hitH `div` 2)) (max 1 (rect_width r0)) hitH
        in DraggerSpec draggerR X.xC_sb_v_double_arrow (DragPair mIsMaster idx pairTop pairBot)

-- | Convert a pointer @(x, y)@ position during a drag into a clamped split
--   ratio and dispatch the corresponding 'TileResizeMsg'.
runDrag :: DraggerAction -> Position -> Position -> X ()
runDrag (DragMaster masterOnRight outerLeft outerRight) x _ = do
    let minPx = 32
        spanX = max 1 (outerRight - outerLeft)
        cx    = if spanX <= 2 * minPx
                then (outerLeft + outerRight) `div` 2
                else max (outerLeft + minPx) (min (outerRight - minPx) x)
        frac  = if masterOnRight
                then fromIntegral (outerRight - cx) % fromIntegral spanX
                else fromIntegral (cx - outerLeft) % fromIntegral spanX
    sendMessage (SetMasterFrac frac)
runDrag (DragPair mIsMaster idx pairTop pairBot) _ y = do
    let minPx = 32
        pairH = max 1 (pairBot - pairTop)
        p     = if pairH <= 2 * minPx
                then 1 % 2
                else let cy = max (pairTop + minPx) (min (pairBot - minPx) y)
                     in fromIntegral (cy - pairTop) % fromIntegral pairH
    sendMessage (SetColPairSplit mIsMaster idx p)

-- | Clamp a rectangle inside the screen bounds @sr@ with width/height >= 1
--   (X11 raises BadValue if a window is created or resized to 0 width/height).
sanitizeRect :: Rectangle -> Rectangle -> Rectangle
sanitizeRect (Rectangle sx sy sw sh) (Rectangle x y w h) =
    let x' = max sx (min (sx + fi sw - 1) x)
        y' = max sy (min (sy + fi sh - 1) y)
        w' = max 1 (min (fi (sx + fi sw - x')) w)
        h' = max 1 (min (fi (sy + fi sh - y')) h)
    in Rectangle x' y' w' h'

-- | Focus the workspace on the screen containing @(px, py)@ if not already focused.
focusScreenAt :: Position -> Position -> X ()
focusScreenAt px py = do
    ms <- pointScreen px py
    whenJust ms $ \scr -> do
        let targetTag = W.tag (W.workspace scr)
        curTag <- gets (W.currentTag . windowset)
        when (targetTag /= curTag) $ windows (W.view targetTag)

-- | Start an XMonad 'mouseDrag' while keeping the resize cursor visible.
--   XMonad's 'mouseDrag' grabs the pointer with the default cursor, so we
--   immediately re-grab with our custom cursor and free it on drag completion.
dragWithCursor :: X.Glyph -> (Position -> Position -> X ()) -> X ()
dragWithCursor cursorGlyph f = do
    drag <- gets dragging
    case drag of
        Just _  -> return ()
        Nothing -> do
            d <- asks display
            root <- asks theRoot
            cur <- io $ X.createFontCursor d cursorGlyph
            mouseDrag f (io $ X.freeCursor d cur)
            _ <- io $ X.grabPointer d root False (buttonReleaseMask .|. pointerMotionMask)
                        grabModeAsync grabModeAsync none cur currentTime
            return ()
