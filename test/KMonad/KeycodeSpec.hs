module KMonad.KeycodeSpec (spec) where

import KMonad.Args.Parser (buttonP, buttonP', parseTokens)
import KMonad.Parsing (runParser, eof)
import KMonad.Args.Types (DefButton(..), DefSrc(..), DefLayer(..), DefLayerSetting(..), KExpr(..))
import KMonad.Keyboard
import KMonad.Util.MultiMap as Q
import KMonad.Prelude
import KMonad.Util
import RIO.List (sort)
import qualified RIO.Text as T
import qualified RIO.Text.Partial as T (head)

import qualified KMonad.Keyboard.IO.Mac.Types as Mac (kcMapRaw)
import qualified KMonad.Keyboard.IO.Windows.Types as Win (winCodeKeyCodeMapping)

import Test.Hspec
import Test.QuickCheck (property)
import qualified RIO.HashSet as S

spec :: Spec
spec = do

  it "displays every key and switch using the preferred alias" $
    forM_ [minBound .. maxBound] $ \code -> do
      let compareNames a b = compare (T.length a) (T.length b) <> compare (T.head b) (T.head a)
          name = minimumByOf (_Just . folded) compareNames (keyNames ^. at code)
          keyLabel = "<" <> fromMaybe (tshow code) name <> ">"
      textDisplay code `shouldBe` keyLabel
      textDisplay (mkPress code) `shouldBe` "Press " <> keyLabel
      textDisplay (mkRelease code) `shouldBe` "Release " <> keyLabel

  it "reverses shared aliases and removes duplicate pairs" $ do
    let names = Q.fromSingletons [(KeyA, 'a'), (KeyB, 'a'), (KeyA, 'a'), (KeyA, 'b')]
    sort (Q.reverse names ^.. Q.itemed)
      `shouldBe` sort [('a', KeyA), ('a', KeyB), ('b', KeyA)]

  it "unions repeated groups, retaining empty keys and each distinct pair" $
    property $ \groups -> do
      let m = Q.mkMultiMap (groups :: [(Bool, [Int])])
      forM_ [True, False] $ \k -> do
        let xs = [vs | (key, vs) <- groups, key == k]
        m ^. at k `shouldBe` if null xs then Nothing else Just (S.fromList (concat xs))
      sort (m ^.. Q.itemed) `shouldBe`
        sort (S.toList (S.fromList [(k,v) | (k,vs) <- groups, v <- vs]))

  it "No duplicate keycode names" $
    duplicatesWith snd (keyNames ^.. Q.itemed) `shouldBe` []

  it "parses every keycode alias before a closing delimiter" $
    forM_ (keyNames ^.. Q.itemed) $ \(code, name) ->
      parseTokens ("(defsrc (press-only " <> name <> "))")
        `shouldBe` Right [KDefSrc (DefSrc Nothing [KPressOnly code])]

  it "matches the full bare-button grammar for key names and malformed suffixes" $ do
    let names = map snd (keyNames ^.. Q.itemed) <> ["quot","pipe","cln","tild","udrs","lprn","rprn"]
    forM_ names $ \name -> do
      let parse p suffix = runParser (p <* eof) "" (name <> suffix)
      -- Some names (e.g. pause) require arguments as top-level keywords.
      forM_ (parse (buttonP' True) "") $ \expected ->
        parse buttonP "" `shouldBe` Right expected
      forM_ ["unknown", " #|unfinished"] $ \suffix ->
        parse buttonP suffix `shouldSatisfy` isLeft
  it "distinguishes a bare pause key from a pause command" $
    runParser (buttonP <* eof) "" "pause" `shouldBe` Right (KEmit KeyPause)
  it "preserves named buttons and their longer prefix forms in layers" $ do
    let names = ["_", "XX", "X", "@", "@name", "@@", "#", "#(a b)", "P", "P25",
                 "C-S-a", "RS-@foo", "M-(tap-next a b)", "\\_", "\\(", "\\)", "+", "+~"]
        parse p = runParser (p <* eof) ""
    forM_ names $ \name -> case parse (buttonP' True) name of
      Left err -> expectationFailure (show err)
      Right expected -> do
        parse buttonP name `shouldBe` Right expected
        parseTokens ("(deflayer base " <> name <> ")")
          `shouldBe` Right [KDefLayer (DefLayer "base" [LButton expected])]
    forM_ ["_x", "XXx", "C-", "RS-", "P25x", "@name #|unfinished", "#(a"] $
      \name -> parse buttonP name `shouldSatisfy` isLeft

  describe "MacOS keycodes" $ checkOsMapping Mac.kcMapRaw
  describe "Windows keycodes" $ checkOsMapping Win.winCodeKeyCodeMapping

checkOsMapping :: (Show a, Ord a) => [(a, Keycode)] -> Spec
checkOsMapping m = do
  -- To check for typos, ...
  let difference = filter (uncurry (/=)) $ zip <*> sort $ m
  let m' = fst <$> difference
  let sortedM' = snd <$> difference
  it "Raw list is sorted" $
    m' `shouldBe` sortedM' -- Only shows unsorted indexes when failing
