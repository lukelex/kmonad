module KMonad.ComposeSeqSpec (spec) where

import KMonad.Args.Parser
import KMonad.Args.Types
import KMonad.Keyboard.ComposeSeq
import KMonad.Keyboard.Keycode
import KMonad.Parsing
import KMonad.Prelude
import KMonad.Util

import Test.Hspec
import qualified Test.QuickCheck as QC
import qualified Text.Megaparsec.Char.Lexer as Lexer

import RIO.List (repeat)
import qualified RIO.Text as T

spec :: Spec
spec = describe "compose-sequences" $ do
  validSeqs
  noDuplicates
  it "consumes the same whitespace and comments as the original lexer" $
    QC.forAll (QC.listOf (QC.elements [" ", "\t", "\n", "\x2003", ";;", ";", "#", "#|", "|#", "x"])) $ \chunks ->
      let input = T.concat chunks
          remaining :: Parser () -> Either ParseError Text
          remaining parser = first ParseError $ runParser (parser *> getInput) "" input
          original = Lexer.space space1 (Lexer.skipLineComment ";;") (Lexer.skipBlockComment "#|" "|#")
      in remaining sc `shouldBe` remaining original
  it "keeps repeated compose characters separate from adjacent keys" $
    parseTokens "(deflayer base © a ©)" `shouldBe`
      Right [KDefLayer (DefLayer "base" (map LButton [copyright, KEmit KeyA, copyright]))]
  it "rejects a compose character attached to another token" $
    parseTokens "(deflayer base ©a)" `shouldSatisfy` isLeft
  it "skips mixed comments and Unicode whitespace around compose and macro tokens" $
    parseTokens " \t;; start\n(deflayer base\x2003© #|block|# ;; line\n #(a ©) #|end|#)"
      `shouldBe` Right [KDefLayer (DefLayer "base"
        [LButton copyright, LButton (KTapMacro [KEmit KeyA, copyright] Nothing)])]
  it "rejects unterminated comments after a compose character" $
    parseTokens "(deflayer base © #|missing)" `shouldSatisfy` isLeft
  it "keeps standalone semicolon and hash bindings" $
    parseTokens "(deflayer base ; #)" `shouldBe`
      Right [KDefLayer (DefLayer "base"
        [LButton (KEmit KeySemicolon), LButton (KAroundImplicit (KEmit KeyLeftShift) (KEmit Key3))])]
 where
  copyright = KComposeSeq [KEmit KeyO, KEmit KeyC]
  noDuplicates = describe "No duplicate compose sequence definitions" $ do
    noDuplicates' _1 "Compose sequences"
    noDuplicates' _2 "Characters"
    noDuplicates' _3 "Character names"
  noDuplicates' field desc = it desc $ duplicatesWith (view field) ssComposed `shouldBe` []
  validSeqs = describe "Compose sequences are valid" $
    case foldr (zipWith (++)) (repeat []) $ checkComposeSeq <$> ssComposed of
      [notCmpSeqs, notAsExpected, notAsExpectedE2E] -> do
        it "All are compose sequences" $ notCmpSeqs `shouldBe` []
        it "All match as expected" $ notAsExpected `shouldBe` []
        it "All parse in E2E" $ notAsExpectedE2E `shouldBe` []
      _ -> error "Invalid number of conditions in compose sequence checks"

  checkComposeSeq :: (Text, Char, Text) -> [[Text]]
  checkComposeSeq (expected, c, name) =
    [ parsesAsValidComposeSeq actualSeq
    , actualSeq == expectedSeq
    , actualE2E == expectedE2E
    ] <&> bool [name] []
   where
    actualSeq = runParser buttonP "" c'
    expectedSeq = runParser (KComposeSeq <$> some buttonP <* eof) "" expected
    actualE2E = parseTokens $ "(deflayer <test> " <> c' <> " )"
    expectedE2E = first ParseError expectedSeq <&> \x -> [KDefLayer (DefLayer "<test>" [LButton x])]
    c' = T.singleton c

  parsesAsValidComposeSeq (Right (KComposeSeq seq')) = all isSimple seq'
  parsesAsValidComposeSeq _ = False
  isSimple (KEmit _) = True
  isSimple (KAroundImplicit (KEmit KeyLeftShift) (KEmit _)) = True
  isSimple _ = False
