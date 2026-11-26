module Utils where

import Control.Monad (filterM, liftM, when)
import Control.Monad.Trans.Maybe
import Data.Functor ((<&>))
import Data.List qualified as L
import Data.List.Unique (allUnique)
import Data.Map qualified as Map
import Data.Maybe
import Data.Set qualified as Set
import XMonad
import XMonad.Prelude (Endo (..), WindowScreen)
import XMonad.StackSet qualified as W
import XMonad.Util.PureX (curScreenId)
import XMonad.Util.WindowProperties (getProp32s)
import XMonad.Util.XUtils (pixelToString)

setWindowBorderColor :: Pixel -> Window -> X ()
setWindowBorderColor c win = withDisplay $ \dpy -> do
  colorName <- io (pixelToString dpy c)
  setWindowBorderWithFallback dpy win colorName c

onWindowsCount :: (Int -> X ()) -> X ()
onWindowsCount f = do
  winCount <- length . W.index . windowset <$> get
  f winCount

liftMaybeT :: (Monad m) => m a -> MaybeT m a
liftMaybeT act = MaybeT $ Just `liftM` act

numToKey :: Int -> String
numToKey s = ["m", ",", ".", "j", "k", "l", "u", "i", "o", "-"] !! (s - 1)

-- from https://www.reddit.com/r/xmonad/comments/hm2tg0/how_to_toggle_floating_state_on_a_window/
toggleFloat :: Window -> X ()
toggleFloat w =
  windows
    ( \s ->
        if Map.member w (W.floating s)
          then W.sink w s
          else W.float w (W.RationalRect 0 0 1 1) s
    )

-- Query: starts with
(^=?) :: (Eq a) => Query [a] -> [a] -> Query Bool
q ^=? x = L.isPrefixOf x <$> q

logMaster :: X Bool
logMaster = withWindowSet isM
  where
    isM ss = return $ case W.stack . W.workspace . W.current $ ss of
      Just (W.Stack _ [] _) -> True
      _ -> False

withFocusedG :: (Window -> X a) -> X (Maybe a)
withFocusedG f = withWindowSet $ mapM f . W.peek

logFocusedScreenRect :: X Rectangle
logFocusedScreenRect = withWindowSet $ return . screenRect . W.screenDetail . W.current

logWinCount :: X Int
logWinCount = length . W.index . windowset <$> get

logIsVerticalScreen :: X Bool
logIsVerticalScreen = do
  rect <- logFocusedScreenRect
  return $ rect_height rect > rect_width rect

data ScreenType = Screen1080p | Screen2K | ScreenUltraWide
  deriving (Show, Eq)

-- | Determine screen type based on physical dimensions and aspect ratio
logScreenType :: X ScreenType
logScreenType = do
  rect <- logFocusedScreenRect
  isVertical <- logIsVerticalScreen
  let (w, h) =
        if isVertical
          then (rect_height rect, rect_width rect)
          else (rect_width rect, rect_height rect)
      aspectRatio = (fromIntegral w :: Double) / fromIntegral h
  return $
    if aspectRatio > 2.0
      then ScreenUltraWide
      else
        if w > 2560 -- 2K width threshold
          then Screen2K
          else Screen1080p

trimPrefixWithList :: [String] -> String -> String
-- trimPrefixWithList _ Nothing = Nothing
trimPrefixWithList xs s = case mapMaybe (`L.stripPrefix` s) xs of
  [] -> s
  n : _ -> trimPrefixWithList xs n

trimLayoutModifiers :: String -> String
trimLayoutModifiers = trimPrefixWithList ["Spacing", " "]

isMaster :: W.StackSet i l a s sd -> Bool
isMaster ss = case W.stack . W.workspace . W.current $ ss of
  Just (W.Stack _ [] _) -> True
  _ -> False

isFloating :: Window -> X Bool
isFloating w = do
  ws <- gets windowset
  return $ Map.member w (W.floating ws)

existsFloating :: X Bool
existsFloating = withWindowSet $ \winSet -> do
  let ws = W.integrate' (W.stack . W.workspace . W.current $ winSet)
      allFloatings = W.floating winSet
  return $ not $ allUnique $ ws <> Map.keys allFloatings

-- comes from https://gist.github.com/gilbertw1/603c3af68a21a10f1833
skipFloating ::
  (Eq a, Ord a) =>
  W.StackSet i l a s sd ->
  (W.StackSet i l a s sd -> W.StackSet i l a s sd) ->
  W.StackSet i l a s sd
skipFloatingR ::
  (Eq a, Ord a) =>
  W.StackSet i l a s sd ->
  Maybe a ->
  (W.StackSet i l a s sd -> W.StackSet i l a s sd) ->
  W.StackSet i l a s sd
skipFloating stacks f
  | isNothing curr = stacks
  | -- short circuit if there is no currently focused window
    otherwise =
      skipFloatingR stacks curr f
  where
    curr = W.peek stacks
skipFloatingR stacks startWindow f
  | isNothing nextWindow = stacks
  | -- next window is nothing return current stack set
    nextWindow == startWindow =
      newStacks
  | -- if next window is the starting window then return the new stack set
    Map.notMember (fromJust nextWindow) (W.floating stacks) =
      newStacks
  | -- if next window is not a floating window return the new stack set
    otherwise =
      skipFloatingR newStacks startWindow f -- the next window is a floating window so keep recursing (looking)
  where
    newStacks = f stacks
    nextWindow = W.peek newStacks

runManageHook :: ManageHook -> Window -> X ()
runManageHook hook w = userCodeDef (Endo id) (runQuery hook w) >>= windows . appEndo

floatOnScreen :: (ScreenId -> W.RationalRect) -> ManageHook
floatOnScreen f =
  ask >>= \w -> doF $ \s -> do
    let sid = W.screen $ W.current s
    W.float w (f sid) s

-- | Returns True if the given RationalRect covers the entire screen
isFullScreen :: W.RationalRect -> Bool
isFullScreen (W.RationalRect x y w h) =
  x == 0
    && y == 0
    && w == 1
    && h == 1

{- | Run an action; if it moves focus to another screen, flash the focused
window there. The flash flips the window's @_WEISS_FLASH@ property between 1
and 2, and a picom rule animates on that change (see nix-config picom.nix).
-}
withScreenFlash :: X () -> X ()
withScreenFlash act = do
  before <- curScreenId
  act
  after <- curScreenId
  when (before /= after) $ withFocused flashWindow

flashWindow :: Window -> X ()
flashWindow w = do
  old <- getProp32s "_WEISS_FLASH" w
  let new = if old == Just [1] then 2 else 1
  atom <- getAtom "_WEISS_FLASH"
  withDisplay $ \d -> io $ changeProperty32 d w atom cARDINAL propModeReplace [new]
