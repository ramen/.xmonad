{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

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

data TileResizeMsg
    = SetMasterFrac !Rational
    | SetColPairSplit !(Maybe Bool) !Int !Rational

instance Message TileResizeMsg

data WeightedTall a = WeightedTall
    { wtNMaster       :: !Int
    , wtFracIncrement :: !Rational
    , wtMasterFrac    :: !Rational
    , wtMasterWeights :: ![Rational]
    , wtSlaveWeights  :: ![Rational]
    } deriving (Show, Read)

weightedTall :: Int -> Rational -> Rational -> WeightedTall a
weightedTall nm inc frac = WeightedTall nm inc frac [] []

instance LayoutClass WeightedTall a where
    pureLayout wt sr s =
        let ws = W.integrate s
            n  = length ws
            nm = wtNMaster wt
        in case n of
            0 -> []
            _ | n <= nm   -> zip ws (splitVerticallyByWeights n (wtMasterWeights wt) sr)
              | nm <= 0   -> zip ws (splitVerticallyByWeights n (wtSlaveWeights wt) sr)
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

    description _ = "Tall"

clampFrac :: Rational -> Rational
clampFrac = max (1 % 20) . min (19 % 20)

quantizeWeight :: Rational -> Rational
quantizeWeight w = max 1 (round (w * 10000)) % 10000

updatePairWeights :: Int -> Rational -> [Rational] -> [Rational]
updatePairWeights idx p ws =
    let padded = take (idx + 2) (ws ++ repeat 1) ++ drop (idx + 2) ws
        (before, rest) = splitAt idx padded
    in case rest of
        (a : b : after) ->
            let total = a + b
                a' = quantizeWeight (p * total)
                b' = quantizeWeight ((1 - p) * total)
            in before ++ (a' : b' : after)
        _ -> padded

splitHorizontallyBy :: Rational -> Rectangle -> (Rectangle, Rectangle)
splitHorizontallyBy f (Rectangle sx sy sw sh) =
    let lw = floor (fromIntegral sw * f)
        leftRect  = Rectangle sx sy lw sh
        rightRect = Rectangle (sx + fi lw) sy (sw - lw) sh
    in (leftRect, rightRect)

splitVerticallyByWeights :: Int -> [Rational] -> Rectangle -> [Rectangle]
splitVerticallyByWeights k weights (Rectangle sx sy sw sh)
    | k <= 0    = []
    | otherwise =
        let ws    = take k (weights ++ repeat 1)
            total = sum ws
            cums  = scanl (+) 0 ws
            ys    = map (\c -> sy + fi (round (fromIntegral sh * c / total) :: Int)) cums
        in zipWith (\y0 y1 -> Rectangle sx y0 sw (max 1 (fi (y1 - y0)))) ys (drop 1 ys)

data DraggerAction
    = DragMaster !Bool !Position !Position
    | DragPair !(Maybe Bool) !Int !Position !Position
    deriving (Show, Read)

data DraggerSpec = DraggerSpec
    { dsRect   :: !Rectangle
    , dsCursor :: !X.Glyph
    , dsAction :: !DraggerAction
    }

newtype DividerModifier a = DividerModifier [(Window, X.Glyph, DraggerAction)]
    deriving (Show, Read)

mouseTileDividers :: l a -> ModifiedLayout DividerModifier l a
mouseTileDividers = ModifiedLayout (DividerModifier [])

instance LayoutModifier DividerModifier Window where
    redoLayout (DividerModifier oldDraggers) sr _ wrs = do
        let specs = buildDividerSpecs sr wrs
        newWins <- syncDraggers [(w, g) | (w, g, _) <- oldDraggers]
                                [(dsRect s, dsCursor s) | s <- specs]
        let draggerWrs = zip newWins (map dsRect specs)
            newState   = zipWith (\w s -> (w, dsCursor s, dsAction s)) newWins specs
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

syncDraggers :: [(Window, X.Glyph)] -> [(Rectangle, X.Glyph)] -> X [Window]
syncDraggers oldWins desired
    | map snd oldWins == map snd desired = return (map fst oldWins)
    | otherwise = do
        mapM_ (deleteWindow . fst) oldWins
        mapM (uncurry (flip createDraggerWindow)) desired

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

buildDividerSpecs :: Rectangle -> [(Window, Rectangle)] -> [DraggerSpec]
buildDividerSpecs sr wrs
    | length wrs <= 1 = []
    | otherwise =
        let cols = groupBy (\a b -> colKey a == colKey b)
                 $ sortOn (\(_, r) -> (rect_x r, rect_y r)) wrs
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

verticalDivider :: Bool -> Rectangle -> [(Window, Rectangle)] -> [(Window, Rectangle)] -> DraggerSpec
verticalDivider masterOnRight sr leftCol rightCol =
    let lr = snd (head leftCol)
        rr = snd (head rightCol)
        leftRight  = rect_x lr + fi (rect_width lr)
        rightLeft  = rect_x rr
        gap        = max 0 (rightLeft - leftRight)
        halfGap    = gap `div` 2
        outerLeft  = rect_x lr - halfGap
        outerRight = rect_x rr + fi (rect_width rr) + halfGap
        midX       = (leftRight + rightLeft) `div` 2
        hitW       = max 12 (fi gap + 4)
        topY       = minimum (map (rect_y . snd) (leftCol ++ rightCol))
        botY       = maximum (map (\(_, r) -> rect_y r + fi (rect_height r)) (leftCol ++ rightCol))
        draggerR   = sanitizeRect sr $ Rectangle (midX - fi (hitW `div` 2)) topY hitW (max 1 (fi (botY - topY)))
    in DraggerSpec draggerR X.xC_sb_h_double_arrow (DragMaster masterOnRight outerLeft outerRight)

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

sanitizeRect :: Rectangle -> Rectangle -> Rectangle
sanitizeRect (Rectangle sx sy sw sh) (Rectangle x y w h) =
    let x' = max sx (min (sx + fi sw - 1) x)
        y' = max sy (min (sy + fi sh - 1) y)
        w' = max 1 (min (fi (sx + fi sw - x')) w)
        h' = max 1 (min (fi (sy + fi sh - y')) h)
    in Rectangle x' y' w' h'

focusScreenAt :: Position -> Position -> X ()
focusScreenAt px py = do
    ms <- pointScreen px py
    whenJust ms $ \scr -> do
        let targetTag = W.tag (W.workspace scr)
        curTag <- gets (W.currentTag . windowset)
        when (targetTag /= curTag) $ windows (W.view targetTag)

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
