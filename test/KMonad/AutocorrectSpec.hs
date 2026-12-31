module KMonad.AutocorrectSpec (spec) where

import KMonad.Args.Types
import KMonad.Keyboard
import qualified KMonad.Model.Autocorrect as AC
import KMonad.Prelude
import KMonad.Test.Config (build,layer,message,withConfigFile)
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let dict = "(defautocorrect \"teh\" \"the\" \"the\" \"teh\") "
      layout = "(defsrc t e h u i x spc z) " <>
        "(deflayer base t e h (autocorrect-undo) (autocorrect-toggle) x spc z)"
      base = dict <> layout
      keys = concatMap tap
      run text events = checkApp text (map Right events)
      typo = keys [KeyT,KeyE,KeyH]
      space = tap KeySpace
      erase = keys [KeyBackspace,KeyBackspace]
      fixed = typo <> erase <> keys [KeyH,KeyE] <> space
      typed = typo <> space
      shift events = [mkPress KeyLeftShift] <> events <> [mkRelease KeyLeftShift]
      config extra = dict <> "(defsrc t e h spc a z) (deflayer base t e h spc " <> extra <> " z)"
  it "rejects empty, oversized, invalid and ambiguous dictionaries" $ do
    forM_ [[],[("","the")],[("Teh","the")],[("a","a")],[("x","é")],
           [("a","b"),("a","c")],[(pack (replicate 33 'x'),"x")],replicate 10001 ("a","b")] $ \pairs ->
      isLeft (AC.compile [KeySpace] pairs) `shouldBe` True
    forM_ [[],[KeyEnter],[KeyT]] $ \stops ->
      isLeft (AC.compile stops [("a","b")]) `shouldBe` True
    build [layer "base" KAutocorrectToggle] `shouldThrow` message "Invalid defautocorrect: missing dictionary"
    build [layer "base" KBlock,KDefAutocorrect Nothing [KeySpace] []]
      `shouldThrow` message "Invalid defautocorrect: empty dictionary"
  it "applies file and inline dictionary entries in the same session" $
    withConfigFile "teh the\n" $ \path -> do
      let combined = "(defautocorrect :file " <> pack (show path) <> " \"the\" \"teh\") " <> layout
          inlineWord = keys [KeyT,KeyH,KeyE]
      run combined (typed <> inlineWord <> space)
        (fixed <> inlineWord <> erase <> keys [KeyE,KeyH,KeySpace])
  it "checks for duplicate words across file and inline entries" $
    withConfigFile "teh the\n" $ \path ->
      build [layer "base" KBlock,KDefAutocorrect (Just (pack path)) [KeySpace] [("teh","ten")]]
        `shouldThrow` message "Invalid defautocorrect: duplicate word: teh"
  it "rejects separate dictionaries instead of silently picking one" $
    build [layer "base" KBlock,KDefAutocorrect Nothing [KeySpace] [("teh","the")],
           KDefAutocorrect Nothing [KeySpace] [("adn","and")]]
      `shouldThrow` message "Encountered duplicate block of type: defautocorrect"
  it "parses dictionary files with comments and reports line numbers" $ do
    AC.filePairs "# comment\nteh the # typo\n\nadn and\r\n" `shouldBe` Right [("teh","the"),("adn","and")]
    AC.filePairs "\nx y z" `shouldBe` Left "expected two words on dictionary line 2"
  it "explains validation failures at configuration time" $ do
    let invalid stops pairs why = build [layer "base" KBlock,KDefAutocorrect Nothing stops pairs]
          `shouldThrow` message ("Invalid defautocorrect: " <> why)
    invalid [KeyEnter] [("a","b")] "boundaries must be space, dot, comma or semicolon"
    invalid [KeySpace] (replicate 10001 ("a","b")) "too many entries (maximum 10000)"
    invalid [KeySpace] [("","b")] "expected 1 to 32 lowercase ASCII letters per word"
    invalid [KeySpace] [("a","a")] "identical source and replacement"
    invalid [KeySpace] [("a","b"),("a","c")] "duplicate word: a"
  it "corrects only at a delimiter and never recursively expands a replacement" $
    run base (typed <> typo) (fixed <> typo)
  it "recognizes all 26 letters and preserves title case for a one-letter source" $ do
    let alphabet = zip "qwertyuiopasdfghjklzxcvbnm"
          ([KeyQ .. KeyP] <> [KeyA .. KeyL] <> [KeyZ .. KeyM])
        pairs = [(pack [c],"ab") | (c,_) <- alphabet]
        initial = either (error . unpack) id (AC.compile [KeySpace] pairs)
        correct k = AC.press KeySpace False True (fst (AC.press k True True initial))
    forM_ [minBound .. maxBound] $ \k -> do
      let (next,out) = correct k
      if k == KeyA then do
        out `shouldBe` tap KeyB
        snd (AC.command AC.Undo True next) `shouldBe` erase <> space
      else if k `elem` map snd alphabet then do
        out `shouldBe` tap KeyBackspace <> shift (tap KeyA) <> tap KeyB
        snd (AC.command AC.Undo True next) `shouldBe`
          keys (replicate 3 KeyBackspace) <> shift (tap k) <> space
      else out `shouldBe` []
  it "never treats a suffix of a longer word as a match" $ property $ \flags ->
    let prefix = keys (KeyX : [if b then KeyX else KeyT | b <- flags])
    in run base (prefix <> typed <> typed) (prefix <> typed <> fixed)
  it "undoes once and restores the original delimiter" $
    run base (typed <> keys [KeyU,KeyU]) (fixed <> tap KeyBackspace <> erase <> keys [KeyE,KeyH,KeySpace])
  it "invalidates undo after intervening typing" $
    run base (typed <> keys [KeyX,KeyU]) (fixed <> tap KeyX)
  it "resets silently and discards undo when cursor context changes" $ do
    let initial = either (error . unpack) id (AC.compile [KeySpace] [("teh","the")])
        step state k = fst (AC.press k False True state)
        corrected = foldl' step initial [KeyT,KeyE,KeyH,KeySpace]
        (reset,out) = AC.command AC.Reset False corrected
    out `shouldBe` []
    snd (AC.command AC.Undo True reset) `shouldBe` []
  it "refuses undo while the delimiter is still down" $
    run base (typo <> [mkPress KeySpace] <> tap KeyU <> [mkRelease KeySpace] <> tap KeyU) fixed
  it "abandons a word when backspace crosses an unknown boundary" $
    run (config "bspc") (tap KeyA <> typed <> typed) (tap KeyBackspace <> typed <> fixed)
  it "ignores a shortcut even if it produces a dictionary word" $
    run (config "lctl") ([mkPress KeyA] <> typo <> [mkRelease KeyA] <> space <> typed)
      ([mkPress KeyLeftCtrl] <> typo <> [mkRelease KeyLeftCtrl] <> space <> fixed)
  it "clears partial words on toggle" $
    run base (typo <> tap KeyI <> space <> typed <> tap KeyI <> typed) (typed <> typed <> fixed)
  it "accepts alternative punctuation boundaries" $
    run ("(defautocorrect :boundaries (spc .) \"teh\" \"the\") " <>
         "(defsrc t e h . z) (deflayer base t e h . z)")
      (typo <> tap KeyDot) (typo <> erase <> keys [KeyH,KeyE,KeyDot])
  it "supports shorter and longer edits without erasing a shared prefix" $
    run ("(defautocorrect \"tt\" \"t\" \"e\" \"eh\") " <> layout)
      (keys [KeyT,KeyT,KeySpace,KeyE,KeySpace]) (keys [KeyT,KeyT,KeyBackspace,KeySpace,KeyE,KeyH,KeySpace])
  it "preserves title case and uppercase and skips mixed case" $ do
    let cfg = config "lsft"
        upper xs = [mkPress KeyA] <> xs <> [mkRelease KeyA]
    run cfg (upper (tap KeyT) <> keys [KeyE,KeyH,KeySpace])
      (shift (tap KeyT) <> keys [KeyE,KeyH] <> erase <> keys [KeyH,KeyE,KeySpace])
    run cfg (upper typo <> space) (shift typo <> erase <> shift (keys [KeyH,KeyE]) <> space)
    run cfg (tap KeyT <> upper (tap KeyE) <> tap KeyH <> space)
      (tap KeyT <> shift (tap KeyE) <> tap KeyH <> space)
  it "discards a pending correction across a Unicode pair and resumes on the next word" $
    run (config "(unicode eacute Eacute)") (typo <> tap KeyA <> space <> typed)
      (typo <> keys [KeyRightAlt,KeyApostrophe,KeyE] <> space <> fixed)
  it "preserves Caps Word casing" $
    run (config "(caps-word)") (tap KeyA <> typed)
      (concatMap (shift . tap) [KeyT,KeyE,KeyH] <> erase <> shift (keys [KeyH,KeyE]) <> space)
  it "accounts for backspace within a word" $
    run (config "bspc") (keys [KeyT,KeyH,KeyA,KeyE,KeyH,KeySpace])
      (keys [KeyT,KeyH,KeyBackspace,KeyE,KeyH] <> erase <> keys [KeyH,KeyE,KeySpace])
  it "does not edit while a letter is held" $
    run base (keys [KeyT,KeyE] <> [mkPress KeyH] <> space <> [mkRelease KeyH])
      (keys [KeyT,KeyE] <> [mkPress KeyH] <> space <> [mkRelease KeyH])
  it "ignores shortcuts, navigation, Repeat and raw strokes" $ do
    run (config "lctl") ([mkPress KeyA] <> typed <> [mkRelease KeyA])
      ([mkPress KeyLeftCtrl] <> typed <> [mkRelease KeyLeftCtrl])
    run (config "left") (typo <> tap KeyA <> space) (typo <> tap KeyLeft <> space)
    run (config "(repeat-key)") (typo <> tap KeyA <> space) (typo <> tap KeyH <> space)
    run (config "(press-only x)") (typo <> tap KeyA <> space) (typo <> [mkPress KeyX] <> space)
  it "resolves layers before matching and keeps Repeat history on the boundary" $
    run (dict <> "(defsrc a s d f g spc z) (deflayer base a s d (repeat-key) (layer-toggle word) spc z)" <>
         "(deflayer word t e h _ _ _ _)")
      ([mkPress KeyG] <> keys [KeyA,KeyS,KeyD] <> [mkRelease KeyG] <> keys [KeySpace,KeyF]) (fixed <> space)
  it "matches after a one-shot and key override resolve" $
    run (dict <> "(defsrc a s e h spc z) (deflayer base (one-shot-mod lsft) s e h spc z)" <>
         "(defoverride (shift s) t)")
      (keys [KeyA,KeyS,KeyE,KeyH,KeySpace]) fixed
  it "records the edit and bypasses autocorrect on playback" $
    run (dict <> "(defsrc a s d t e h spc z) (deflayer base (macro-record 1) (macro-stop) (macro-play 1) t e h spc z)")
      (tap KeyA <> typed <> keys [KeyS,KeyD]) (fixed <> fixed)
