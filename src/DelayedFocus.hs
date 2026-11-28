{- | Focus follows the mouse, but only once the pointer stops moving.

XMonad's built-in focus-follows-mouse focuses every window the pointer
crosses, so moving from window A to C over B makes B the most recent
window in the focus history. This hook takes over the enter events instead.
After an enter, it samples the pointer position on a timer: while the
pointer keeps moving it samples again, and once two samples match it
focuses whatever is under the pointer. Crossing a window without stopping
never focuses it.

XMonad does not receive motion events for client windows (the clients
select them), so the position is polled. Polling runs only between an enter
event and the moment the pointer stops.
-}
module DelayedFocus (delayedFocusHook) where

import Control.Monad (forM_)
import Data.Monoid (All (..))
import XMonad
import XMonad.Util.ExtensibleState qualified as XS
import XMonad.Util.Timer (TimerId, handleTimer, startTimer)

-- | The running sample timer and the pointer position it last saw.
newtype PendingFocus = PendingFocus (Maybe (TimerId, (Position, Position)))

instance ExtensionClass PendingFocus where
  initialValue = PendingFocus Nothing

{- | Use in 'handleEventHook'. The argument is the sampling interval in
seconds; the pointer counts as stopped when it has not moved for one
interval.
-}
delayedFocusHook :: Rational -> Event -> X All
delayedFocusHook interval e@CrossingEvent {ev_event_type = t}
  | t == enterNotify && ev_mode e == notifyNormal = do
      schedule interval (fromIntegral (ev_x_root e), fromIntegral (ev_y_root e))
      pure (All False) -- skip XMonad's immediate focus
delayedFocusHook _ KeyEvent {ev_event_type = t}
  | t == keyPress = do
      -- An XMonad key binding takes precedence over a pending mouse focus.
      XS.put $ PendingFocus Nothing
      pure (All True)
delayedFocusHook interval e = do
  PendingFocus waiting <- XS.get
  forM_ waiting $ \(tid, lastPos) -> handleTimer tid e $ do
    (pos, under) <- pointer
    if pos /= lastPos
      then schedule interval pos -- still moving
      else XS.put (PendingFocus Nothing) >> focusAt pos under
    pure Nothing
  pure (All True)

-- | Start a new sample timer; an older timer is ignored when it fires.
schedule :: Rational -> (Position, Position) -> X ()
schedule interval pos = do
  tid <- startTimer interval
  XS.put $ PendingFocus (Just (tid, pos))

-- | Pointer position and the top-level window under it (0 for none).
pointer :: X ((Position, Position), Window)
pointer = withDisplay $ \dpy -> do
  root <- asks theRoot
  (_, _, under, x, y, _, _, _) <- io $ queryPointer dpy root
  pure ((fromIntegral x, fromIntegral y), under)

{- | Focus the window under the pointer, or its screen when it is over the
root window. 'focus' picks the screen from mousePosition, which XMonad only
sets for pointer events, so pass the sampled position along.
-}
focusAt :: (Position, Position) -> Window -> X ()
focusAt pos under = do
  root <- asks theRoot
  local (\c -> c {mousePosition = Just pos}) $
    focus (if under == 0 then root else under)
