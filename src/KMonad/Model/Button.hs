{-|
Module      : KMonad.Model.Button
Description : How buttons work
Copyright   : (c) David Janssen, 2019
License     : MIT
Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : portable

A button contains 2 actions, one to perform on press, and another to perform on
release. This module contains that definition, and some helper code that helps
combine buttons. It is here that most of the complicated` buttons are
implemented (like TapHold).

-}
module KMonad.Model.Button
  ( -- * Button basics
    -- $but
    Button
  , HasButton(..)
  , onPress
  , onRelease
  , onTap
  , mkButton
  , around
  , tapOn

  -- * Simple buttons
  -- $simple
  , emitB
  , repeatButton
  , capsWord
  , mouse
  , pressOnly
  , releaseOnly
  , modded
  , layerToggle
  , layerLock
  , layerSwitch
  , layerAdd
  , layerRem
  , pass
  , cmdButton

  -- * Button combinators
  -- $combinators
  , aroundOnly
  , aroundWhenAlone
  , aroundNext
  , aroundNextTimeout
  , aroundNextSingle
  , beforeAfterNext
  , layerDelay
  , layerNext
  , tapHold
  , swapHands
  , keyLock
  , adjustTerm
  , layerTapToggle
  , tapDance
  , multiTap
  , tapNext
  , tapHoldNext
  , tapNextRelease
  , tapHoldNextRelease
  , tapNextPress
  , tapHoldNextPress
  , chordalHold
  , flowTap
  , autoShift
  , quickTap
  , leader
  , retroTap
  , tapMacro
  , textMacro
  , unicodePair
  , tapMacroRelease
  , steppedButton
  , stickyKey
  , oneShot
  , cancelShots
  )
where

import KMonad.Prelude

import KMonad.Model.Action
import KMonad.Keyboard
import qualified KMonad.Model.Output as O
import qualified KMonad.Model.Pointer as P
import qualified KMonad.Model.OneShot as Shot
import qualified KMonad.Model.Leader as Leader
import KMonad.Util

import qualified RIO.HashSet as S
import qualified RIO.Vector.Boxed as V

--------------------------------------------------------------------------------
-- $but
--
-- This section contains the basic definition of KMonad's 'Button' datatype. A
-- 'Button' is essentially a collection of 2 different actions, 1 to perform on
-- 'Press' and another on 'Release'.

-- | A 'Button' consists of three 'MonadK' actions, one to take when a press is
-- registered from the OS, and another when a release is registered.
-- With a third when both should happen in sequence. This will only be used
-- by other button such as `tap-macro`.
-- Use 'mkButton' instead of this constructor.
data Button = Button
  { _pressAction   :: !Action -- ^ Action to take when pressed
  , _releaseAction :: !Action -- ^ Action to take when released
  , _tapAction     :: !Action -- ^ Action to take when tapped as a sub button
  }
makeClassy ''Button

-- | Create a 'Button' out of a press and release action
--
-- NOTE: Since 'AnyK' is an existentially qualified 'MonadK', the monadic
-- actions specified must be runnable by all implementations of 'MonadK', and
-- therefore can only rely on functionality from 'MonadK'. I.e. the actions must
-- be pure 'MonadK'.
mkButton :: AnyK () -> AnyK () -> Button
mkButton a b = mkButton' a b $ a *> b

-- | Create a 'Button' out of a press, release action and tap action
--
-- The non standard tap action is useful when inside other buttons
-- like `tap-macro`
mkButton' :: AnyK () -> AnyK () -> AnyK () -> Button
mkButton' a b c = Button (Action a) (Action b) (Action c)

-- | Create a new button with only a 'Press' action
onPress :: AnyK () -> Button
onPress p = mkButton p $ pure ()

onRelease :: AnyK () -> Button
onRelease = mkButton (pure ())

onTap :: AnyK () -> Button
onTap = mkButton' (pure ()) (pure ())

-- | Like 'onPress' but with an alternative button to use for tapping
onPress' :: Button -> AnyK () -> Button
onPress' (Button{_tapAction = Action t}) p = mkButton' p (pure ()) t

--------------------------------------------------------------------------------
-- $running
--
-- Triggering the actions stored in a 'Button'.

-- | Perform both the press and release of a button immediately
tap :: MonadK m => Button -> m ()
tap b = runAction $ b^.tapAction

-- | Perform the press action of a Button and register its release callback.
--
-- This performs the action stored in the 'pressAction' field and registers a
-- callback that will trigger the 'releaseAction' when the release is detected.
press :: MonadK m => Button -> m ()
press b = do
  runAction $ b^.pressAction
  awaitMy Release $ do
    runAction $ b^.releaseAction
    pure Catch

--------------------------------------------------------------------------------
-- $simple
--
-- A collection of simple buttons. These are basically almost direct wrappings
-- around 'MonadK' functionality.

-- | A button that emits a Press of a keycode when pressed, and a release when
-- released.
emitB :: Keycode -> Button
emitB c = fromMaybe (emitButton c) (emitButtons V.!? fromEnum c)

-- These actions are immutable. Press state belongs to each binding's BEnv.
emitButtons :: V.Vector Button
emitButtons = V.fromList (map emitButton [minBound .. maxBound])

emitButton :: Keycode -> Button
emitButton c = mkButton (boundStroke (mkPress c)) (boundStroke (mkRelease c))

repeatButton :: O.Repeat -> Button
repeatButton kind = mkButton (repeatStroke Press kind) (repeatStroke Release kind)

-- | Toggle capitalization until the next word boundary or idle timeout.
capsWord :: O.WordOptions -> Button
capsWord opts = onPress (toggleCapsWord opts)

mouse :: P.Action -> Button
mouse a = mkButton (pointerAction Press a) (pointerAction Release a)

-- | A button that emits only a Press of a keycode.
pressOnly :: Keycode -> Button
pressOnly c = onPress $ emit $ mkPress c

-- | A button that emits only a Release of a keycode.
releaseOnly :: Keycode -> Button
releaseOnly c = onPress $ emit $ mkRelease c

-- | Create a new button that first presses a 'Keycode' before running an inner
-- button, releasing the 'Keycode' again after the inner 'Button' is released.
modded ::
     Keycode -- ^ The 'Keycode' to `wrap around` the inner button
  -> Button  -- ^ The button to nest inside `being modded`
  -> Button
modded modder = around (emitB modder)

-- | Create a button that toggles a layer on and off
layerToggle :: LayerTag -> Button
layerToggle t = mkButton'
  (layerOp $ PushLayer t)
  (layerOp $ PopLayer  t)
  (pure ())

-- | Keep an overlay active independently of its momentary activation.
layerLock :: Maybe LayerTag -> Button
layerLock target = onPress (layerOp (ToggleLock target))

-- | Create a button that switches the base-layer on a press
layerSwitch :: LayerTag -> Button
layerSwitch t = onPress (layerOp $ SetBaseLayer t)

-- | Create a button that adds a layer on a press
layerAdd :: LayerTag -> Button
layerAdd t = onPress (layerOp $ PushLayer t)

-- | Create a button that removes the top instance of a layer on a press
layerRem :: LayerTag -> Button
layerRem t = onPress (layerOp $ PopLayer t)

-- | Create a button that does nothing (but captures the input)
pass :: Button
pass = onPress $ pure ()

-- | Create a button that executes a shell command on press and possibly on
-- release
cmdButton :: Text -> Maybe Text -> Button
cmdButton pr mbR = mkButton (shellCmd pr) (maybe (pure ()) shellCmd mbR)

--------------------------------------------------------------------------------
-- $combinators
--
-- Functions that take 'Button's and combine them to form new 'Button's.

-- | Create a new button from 2 buttons, an inner and an outer. When the new
-- button is pressed, first the outer is pressed, then the inner. On release,
-- the inner is released first, and then the outer.
around ::
     Button -- ^ The outer 'Button'
  -> Button -- ^ The inner 'Button'
  -> Button -- ^ The resulting nested 'Button'
around outer inner = mkButton'
  (runAction (outer^.pressAction)   *> runAction (inner^.pressAction))
  (runAction (inner^.releaseAction) *> runAction (outer^.releaseAction))
  $ runAction (outer^.pressAction)
  *> runAction (inner^.tapAction)
  *> runAction (outer^.releaseAction)

-- | A variant of `around`, which releases its outer button when another key
-- is pressed.
aroundOnly ::
     Button -- ^ The outer 'Button'
  -> Button -- ^ The inner 'Button'
  -> Button -- ^ The resulting nested 'Button'
aroundOnly outer inner = onPress' (around outer inner) $ do
  runAction $ outer^.pressAction
  runAction $ inner^.pressAction
  go =<< matchMy Release
 where
  go :: MonadK m => KeyPred -> m ()
  go isMyRelease = hookF InputHook $ \e ->
    if
      | isMyRelease e -> do
        runAction $ inner^.releaseAction
        runAction $ outer^.releaseAction
        pure Catch
      -- Another key is pressed, so release the modifier immediately.
      | isPress e -> do
        runAction $ outer^.releaseAction
        await isMyRelease $ \_ -> do
          runAction (inner^.releaseAction)
          pure Catch
        pure NoCatch
      | otherwise ->
        go isMyRelease $> NoCatch

-- | A variant of `around-only` that represses its outer button when all other
-- keys after it have been released.
aroundWhenAlone ::
     Button -- ^ The outer 'Button'
  -> Button -- ^ The inner 'Button'
  -> Button -- ^ The resulting nested 'Button'
aroundWhenAlone outer inner = onPress' (around outer inner) $ do
  runAction $ outer^.pressAction
  runAction $ inner^.pressAction
  go S.empty =<< matchMy Release
 where
  go :: MonadK m => HashSet KeyEvent -> KeyPred -> m ()
  go pressed isMyRelease = hookF InputHook $ \e ->
    if
      | isMyRelease e -> do
        runAction $ inner^.releaseAction
        when (null pressed) $ runAction $ outer^.releaseAction
        pure Catch
      | isPress e -> do
        let pressed' = S.insert (releaseFor e) pressed
        when (null pressed) $ runAction $ outer^.releaseAction
        go pressed' isMyRelease
        pure NoCatch
      | otherwise -> do -- some release
        let pressed' = S.delete e pressed
        let shouldPressOuter = S.member e pressed && null pressed'
        inject e
        when shouldPressOuter . after 3 $ runAction $ outer^.pressAction
        await isRelease $ \_ -> go pressed' isMyRelease $> NoCatch
        pure Catch

-- | A 'Button' that, once pressed, will surround the next button with another.
--
-- Think of this as, essentially, a tappable mod. For example, an 'aroundNext
-- KeyCtrl' would, once tapped, then make the next keypress C-<whatever>.
aroundNext ::
     Button -- ^ The outer 'Button'
  -> Button -- ^ The resulting 'Button'
aroundNext b = onPress $ await isPress $ \e -> do
  runAction $ b^.pressAction
  await (== releaseFor e) $ \_ -> do
    runAction $ b^.releaseAction
    pure NoCatch
  pure NoCatch

-- | A 'Button' that, once pressed, will surround the next button within some timeout with another.
--
-- If some other key is not pressed within an interval another button will be triggered as a tap.
aroundNextTimeout ::
     Milliseconds -- ^ How long before we tap
  -> Button       -- ^ The 'Button' to use to surround next
  -> Button       -- ^ The 'Button' to tap on timeout
  -> Button       -- ^ The resulting button
aroundNextTimeout d b t = onPress $ within d (pure isPress) (tap t) $ \trig -> do
  runAction $ b^.pressAction
  await (== releaseFor (trig^.event)) $ \_ -> do
    runAction $ b^.releaseAction
    pure NoCatch
  pure NoCatch

-- | A 'Button' that, once pressed, will surround the next button with another.
--
-- Think of this as, essentially, a tappable mod. For example, an 'aroundNext
-- KeyCtrl' would, once tapped, then make the next keypress C-<whatever>.
--
-- This differs from 'aroundNext' in that it explicitly releases the modifier
-- immediately after the first event, where `aroundSingle` waits around for the
-- original key that was modified to be released itself.
aroundNextSingle ::
     Button -- ^ The outer 'Button'
  -> Button -- ^ The resulting 'Button'
aroundNextSingle b = onPress $ await isPress $ \_ -> do
  runAction $ b^.pressAction
  -- Wait for the next *event*, regardless of what it is
  await (pure True) $ \_ -> do
    runAction $ b^.releaseAction
    pure NoCatch
  pure NoCatch

-- | Create a new button that performs both a press and release of the input
-- button on just a press or release
tapOn ::
     Switch -- ^ Which 'Switch' should trigger the tap
  -> Button -- ^ The 'Button' to tap
  -> Button -- ^ The tapping 'Button'
tapOn Press   b = onPress $ tap b
tapOn Release b = onRelease $ tap b

-- | Create a 'Button' that performs a tap of one button if it is released
-- within an interval. If the interval is exceeded, press the other button (and
-- release it when a release is detected).
tapHold :: Milliseconds -> Button -> Button -> Button
tapHold ms t h = onPress' t $ do
  hold True
  own <- matchMy Release
  let wait remaining = tapTimer remaining (press h *> hold False) $ \tr ->
        if own (tr^.event)
          then tap t *> hold False $> Catch
          else wait (remaining - tr^.elapsed) $> NoCatch
  tappingTerm ms >>= wait

tapTimer :: MonadK m => Milliseconds -> m () -> (Trigger -> m Catch) -> m ()
tapTimer ms action' = registerTap . Hook (Just (Timeout ms action'))

-- | Create a 'Button' that performs a tap of 1 button if the next event is its
-- own release, or else switches to holding some other button if the next event
-- is a different keypress.
tapNext :: Button -> Button -> Button
tapNext t h = onPress' t $ hookF InputHook $ \e -> do
  p <- matchMy Release
  if p e
    then tap t   $> Catch
    else press h $> NoCatch

-- | Like 'tapNext', except that after some interval it switches anyways
tapHoldNext :: Milliseconds -> Button -> Button -> Maybe Button -> Button
tapHoldNext ms t h mtb = onPress $ tappingTerm ms >>= \term -> tapTimer term onTimeout $ \tr -> do
  p <- matchMy Release
  if p $ tr^.event
    then tap t   $> Catch
    else press h $> NoCatch
  where
    onTimeout :: MonadK m =>  m ()
    onTimeout = press $ fromMaybe h mtb

-- | Compile once, and execute a winning binding as a tap.
leader :: Int -> [([Keycode],Button)] -> Either Text Button
leader ms rules = do
  plan <- Leader.compile ms [(keys,b^.tapAction) | (keys,b) <- rules]
  pure (onPress (startLeader plan))

-- | After an idle timeout the hold is live, but an uninterrupted release
-- still taps. Register the release of the hold before the late tap hook.
retroTap :: Milliseconds -> Button -> Button -> Button
retroTap ms t h = tapHoldNextPress ms t h (Just idleHold)
  where
    idleHold = onPress $ do
      press h
      own <- matchMy Release
      await (\e -> own e || isPress e) $ \e ->
        if own e then tap t $> Catch else pure NoCatch

-- | A second press holds the tap key for OS repeat. Only a completed
-- tap or a repeat can arm the next press; a hold never does.
quickTap :: Word64 -> Milliseconds -> Button -> Button -> Maybe Button -> Button
quickTap window ms t h mtb = onPress' t $ do
  again <- recentTap window
  if again then rememberTap *> press t else runAction (firstPress^.pressAction)
  where
    firstPress = tapHoldNextPress ms (onTap (rememberTap *> tap t)) h mtb

-- | Every interrupting press settles a roll as a tap. On timeout keep
-- the target down for OS repeat, dropping Shift before the next press.
autoShift :: Milliseconds -> Keycode -> Button
autoShift ms k = onPress' plain $ do
  modified <- hasModifier
  if modified then press plain else runAction (delayed^.pressAction)
  where
    plain = emitB k
    shifted = aroundOnly (emitB KeyLeftShift) plain
    delayed = chordalHold (\_ _ -> True) ms plain shifted Nothing

-- | Use the wrapped button's tap action immediately during a typing run.
flowTap :: Word64 -> Button -> Button
flowTap window b = onPress' b $ do
  flowing <- inTypingFlow window
  if flowing then tap b else press b

-- | Surround some future button with a before and after tap
beforeAfterNext :: Button -> Button -> Button
beforeAfterNext b a = onPress $ do
  tap b
  await isPress $ \e -> do
    await (== releaseFor e) $ \_ -> do
      tap a
      pure NoCatch
    pure NoCatch


data ReleaseDecision = TapSelf | HoldOther | WaitForRelease [KeyEvent]

-- Only releases of keys pressed since this button went down can trigger a hold.
releaseDecision :: KeyPred -> [KeyEvent] -> KeyEvent -> ReleaseDecision
releaseDecision ownRelease keys e
  | ownRelease e          = TapSelf
  | isPress e             = WaitForRelease (code : keys)
  | code `elem` keys      = HoldOther
  | otherwise             = WaitForRelease keys
  where code = releaseFor e

handleRelease :: MonadK m => Button -> Button -> ([KeyEvent] -> m ())
              -> [KeyEvent] -> KeyEvent -> m Catch
handleRelease t h resume keys e = do
  ownRelease <- matchMy Release
  case releaseDecision ownRelease keys e of
    TapSelf -> tap t *> hold False $> Catch
    -- Activate the hold before unblocking and replaying the deciding release.
    HoldOther -> press h *> hold False *> inject e $> Catch
    WaitForRelease keys' -> resume keys' $> NoCatch

-- | Tap on our own release, or hold if a newer key is released first.
tapNextRelease :: Button -> Button -> Button
tapNextRelease t h = onPress' t $ hold True *> go []
  where
    go :: MonadK m => [KeyEvent] -> m ()
    go keys = hookF InputHook (handleRelease t h go keys)

-- | Like 'tapNextRelease', but press the timeout button (defaulting to the
-- hold button) if the deadline arrives before a deciding release.
tapHoldNextRelease :: Milliseconds -> Button -> Button -> Maybe Button -> Button
tapHoldNextRelease ms t h mtb = onPress' t $ do
  hold True
  tappingTerm ms >>= flip go []
  where

    go :: MonadK m => Milliseconds -> [KeyEvent] ->  m ()
    go ms' ks = tapTimer ms' onTimeout $ \r ->
      handleRelease t h (go (ms' - r^.elapsed)) ks (r^.event)

    onTimeout :: MonadK m =>  m ()
    onTimeout = press (fromMaybe h mtb) *> hold False

-- | Create a button just like tap-release, but also trigger a hold on presses:
-- 1. It is the release of this button: We are tapping
-- 2. It is the press of some other button, we hold
-- 3. It is the release of some other button, ignore.
tapNextPress :: Button -> Button -> Button
tapNextPress t h = onPress' t go
  where
    go :: MonadK m => m ()
    go = hookF InputHook $ \e -> do
      p <- matchMy Release
      if
        -- If the next event is my own release: we act as if we were tapped
        | p e -> doTap
        -- If the next event is a press: we act as if we were held
        | isPress e -> doHold e
        -- Else, if it is a release of some other button, just ignore
        | otherwise -> go $> NoCatch

    -- Behave like a tap
    doTap :: MonadK m => m Catch
    doTap = tap t $> Catch

    -- Behave like a hold:
    -- We catch the event of ButtonX that triggered this action, and then
    -- we rethrow this event after holding.
    doHold :: MonadK m => KeyEvent -> m Catch
    doHold e = press h *> inject e $> Catch

-- | This button is to 'tap-next-press' what 'tap-hold-next' is to 'tap-next'
tapHoldNextPress :: Milliseconds -> Button -> Button -> Maybe Button -> Button
tapHoldNextPress = chordalHold (\_ _ -> False)

-- | A timed dual-role key. Resolve a same-hand roll as a tap before
-- processing the interrupt. Both positions refer to the physical input,
-- regardless of the layer mapping or the button selected by an alias.
chordalHold :: (Keycode -> Keycode -> Bool)
            -> Milliseconds -> Button -> Button -> Maybe Button -> Button
chordalHold sameHand ms t h mtb = onPress' t $ do
  hold True
  tappingTerm ms >>= go
  where
    go :: MonadK m => Milliseconds -> m ()
    go ms' = tapTimer ms' onTimeout $ \r -> do
      p <- matchMy Release
      let e = r^.event
      if
        -- If the next event is my own release: we act as if we were tapped
        | p e -> doTap
        | isPress e -> do
            source <- myBinding
            if sameHand source (e^.keycode)
              then tap t *> hold False $> NoCatch
              else doHold e
        -- Else, if it is a release of some other button, just ignore
        | otherwise -> go (ms' - r^.elapsed) $> NoCatch

    onTimeout :: MonadK m =>  m ()
    onTimeout = press (fromMaybe h mtb) *> hold False

    -- Behave like a tap
    doTap :: MonadK m => m Catch
    doTap = tap t *> hold False $> Catch

    -- Behave like a hold:
    -- We catch the event of ButtonX that triggered this action, and then
    -- we rethrow this event after holding.
    doHold :: MonadK m => KeyEvent -> m Catch
    doHold e = replayAfter e (press h *> hold False) $> Catch

-- | Create a 'Button' that contains a number of delays and 'Button's. As long
-- as the next press is registered before the timeout, the multiTap descends
-- into its list. The moment a delay is exceeded or immediately upon reaching
-- the last button, that button is pressed.
multiTap :: Button -> [(Milliseconds, Button)] -> Button
multiTap l bs = onPress' tap' $ hold True *> go bs
  where
    tap' = case bs of
      []           -> l
      ((_, b) : _) -> b

    go :: MonadK m => [(Milliseconds, Button)] -> m ()
    go []            = press l *> hold False
    go ((ms, b):bs') = do
      -- This is a bit complicated. What we do is:
      -- 1.  We wait for an event
      -- 2A. If it doesn't occur in the interval we press the button from the
      --     list and we are done.
      -- 2B. If we do detect the release of the key that triggered this action,
      --     we must now keep waiting to detect another press.
      -- 2C. If we detect another (unrelated) press event we cancel the
      --     remaining of the multi-tap sequence and trigger a hold on the
      --     current button of the sequence.
      -- 2D. If we detect a release, we ignore it, and recurse.
      -- 3A. After 2B, if we do not detect a press before the interval is up,
      --     we know a tap occurred, so we tap the current button and we are
      --     done.
      -- 3B. If we detect another press of the same key, then the user is
      --     descending into the buttons tied to this multi-tap, so we recurse
      --     on the remaining buttons.
      -- 3C. If we detect any other (unrelated) press event, then the multi-tap
      --     sequence is cancelled like in 2C. We trigger a tap of the current
      --     button of the sequence.
      -- 3D. If we detect a release event, we also cancel the multi-tap sequence.
      let doNext pred onTimeout next cancel ms = tHookF InputHook ms onTimeout $ \t -> do
            pr <- pred
            if | pr (t^.event)      -> next (ms - t^.elapsed) $> Catch
               | isPress (t^.event) -> onTimeout              $> NoCatch
               | otherwise          -> cancel (ms - t^.elapsed) $> NoCatch
      let cancel = tap b *> hold False
      let doHold = press b *> hold False
      let whileReleased = doNext (matchMy Press) cancel (\_ -> go bs') (const cancel)
      let whilePressed = doNext (matchMy Release) doHold whileReleased whilePressed

      whilePressed ms

swapHands :: Map Keycode Keycode -> Button
swapHands table = mkButton' (setMirror (Just table)) (setMirror Nothing) (pure ())

keyLock :: Button
keyLock = onPress armKeyLock

adjustTerm :: Maybe Int -> Button
adjustTerm delta = onPress (changeTerm delta)

-- Keep one hook live per gesture. An interrupt decides the current phase
-- before the interrupting key is mapped. Resolve ownership just once.
tapDance :: Milliseconds -> Button -> Button -> Button -> Button -> Button
tapDance ms t h tt hh = dance ms t 2 tt (\n -> if n == 2 then h else hh)

layerTapToggle :: LayerTag -> Int -> Milliseconds -> Button
layerTapToggle name count ms = dance ms pass count (layerLock (Just name)) (const (layerToggle name))

dance :: Milliseconds -> Button -> Int -> Button -> (Int -> Button) -> Button
dance ms fallback count final held = onPress' fallback $ do
  down <- matchMy Press
  up <- matchMy Release
  let wait predicate finish next remaining = tHookF InputHook remaining finish $ \tr ->
        let e = tr^.event in
        if predicate e then next $> Catch
        else if isPress e then finish $> NoCatch
        else wait predicate finish next (remaining - tr^.elapsed) $> NoCatch
      pressed n = wait up (press (held n)) (released n) ms
      released 1 = tap final
      released n = wait down (tap fallback) (pressed (n-1)) ms
  pressed count

-- | Create a 'Button' that performs a series of taps on press. Note that the
-- last button is only released when the tapMacro itself is released.
tapMacro :: [Button] -> Button
tapMacro = macroWith press

textMacro :: [Button] -> Button
textMacro = macroWith tap

unicodePair :: Button -> Button -> Button
unicodePair plain upper = onPress $ composePair (tap plain) (tap upper)

-- | Create a 'Button' that performs a series of taps on press,
-- except for the last Button, which is tapped on release.
tapMacroRelease :: [Button] -> Button
tapMacroRelease = macroWith (\b -> awaitMy Release (tap b $> Catch))

-- The final key differs only on a physical press. When nested, both
-- variants tap the entire sequence immediately.
macroWith :: (forall m. MonadK m => Button -> m ()) -> [Button] -> Button
macroWith finish bs = mkButton' (go finish bs) (pure ()) (go tap bs)
  where
    go :: MonadK m => (Button -> m ()) -> [Button] -> m ()
    go _ [] = pure ()
    go lastStep [b] = lastStep b
    go lastStep (b:rest) = tap b >> go lastStep rest

-- | Switch to a layer for a period of time, then automatically switch back
layerDelay :: Milliseconds -> LayerTag -> Button
layerDelay d t = onPress $ do
  layerOp (PushLayer t)
  after d (layerOp $ PopLayer t)

-- | Switch to a layer for the next button-press and switch back automaically.
--
-- NOTE: liable to change, this is essentially just `aroundNext` and
-- `layerToggle` combined.
layerNext :: LayerTag -> Button
layerNext t = onPress $ do
  layerOp (PushLayer t)
  await isPress (\_ -> whenDone (layerOp $ PopLayer t) $> NoCatch)

oneShot :: Shot.Target -> Word64 -> Button
oneShot target ms = mkButton
  (layerOp (ChangeShot (Shot.Down target)))
  (layerOp (ChangeShot (Shot.Up target ms)))

cancelShots :: Button
cancelShots = onPress (layerOp (ChangeShot Shot.Cancel))

-- | Make a button into a sticky-key, i.e. a key that acts like it is
-- pressed for the button after it if that button was pressed in the
-- given timeframe.
stickyKey :: Milliseconds -> Button -> Button
stickyKey ms b = mkButton' go (pure ()) doTap
 where
  go :: MonadK m => m ()
  go = hookF InputHook $ \e -> do
    p <- matchMy Release
    if | p e               -> doTap    $> Catch
         -- My own release; we act as if we were tapped
       | not (isRelease e) -> doHold e $> Catch
         -- The press of another button; act like we are held down
       | otherwise         -> go       $> NoCatch
         -- The release of some other button; ignore these

  doHold :: MonadK m => KeyEvent -> m ()
  doHold e = press b *> inject e

  doTap :: MonadK m => m ()
  doTap =
    within ms
           (pure isPress)  -- presses definitely happen after us
           (pure ())
           (\t -> runAction (b^.pressAction)
               *> inject (t^.event)
               *> after 3 (runAction $ b^.releaseAction)
               $> Catch)

-- | Create a button that functions as a different button everything it is pushed
--
-- I.e: first it acts as the first button, then as the second, then as the
-- third, and when finished rotates back to being the first button.
steppedButton :: [Button] -> Button
steppedButton bs = onPress $ go bs
  where
    go [] = undefined
    go [b] = press b
    go (b:bs') = do
      press b
      awaitMy Press $ go bs' $> Catch
