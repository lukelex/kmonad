module KMonad.LayerSpec (spec) where

import KMonad.Keyboard
import KMonad.Model.Action
import KMonad.Model.BEnv
import KMonad.Model.Button (emitB)
import qualified KMonad.Model.Keymap as K
import KMonad.Prelude
import KMonad.Util.LayerStack
import Test.Hspec
import Test.QuickCheck (property)
import qualified RIO.HashSet as S
import qualified RIO.HashMap as M

spec :: Spec
spec = do
  it "replaces duplicate layers wholesale and keeps the last binding per key" $
    property $ \rows -> do
      let definitions = rows :: [(Bool, [(Bool,Int)])]
          actual = mkLayerStack definitions
          expected = M.fromList [(n, M.fromList pairs) | (n,pairs) <- definitions]
      actual ^. maps `shouldBe` S.fromList (M.keys expected)
      forM_ [True,False] $ \n -> forM_ [True,False] $ \k ->
        actual ^? inLayer n k `shouldBe` (M.lookup n expected >>= M.lookup k)
  it "retains an empty replacement layer without stale keys" $ do
    let m = mkLayerStack [(1 :: Int, [(KeyA, True)]), (1, [])]
    m ^? inLayer 1 KeyA `shouldBe` Nothing
    m ^. maps `shouldBe` S.singleton 1
  it "looks through transparent layers in stack order" $ property $ \bindings -> do
    let layers = zip [0 :: Int ..] (bindings :: [Maybe Int])
        m = mkLayerStack [(n, maybe [] (\x -> [(KeyA, x)]) v) | (n,v) <- layers]
        active = m & stack .~ map fst layers
    active ^.. atKey KeyA `shouldBe` catMaybes bindings
    active ^? atKey KeyA `shouldBe` listToMaybe (catMaybes bindings)
    active ^? atKey KeyB `shouldBe` Nothing

  let m = mkLayerStack [("a" :: Text, [(KeyA, 1 :: Int)]), ("b", [])]
  it "moves or removes only the first matching entry in arbitrary stacks" $
    property $ \flags -> do
      let names = map (\b -> if b then "a" else "b") flags
          active = m & stack .~ names
          (prefix, suffix) = break (== "a") names
          rest = prefix <> drop 1 suffix
      fmap (view stack) (pushLayer "a" active)
        `shouldSatisfy` either (const False) (== ("a":rest))
      case popLayer "a" active of
        Left (LayerNotOnStack "a") -> suffix `shouldBe` []
        Left err -> expectationFailure (show err)
        Right updated -> do
          suffix `shouldSatisfy` (not . null)
          updated ^. stack `shouldBe` rest
  it "moves an existing layer to the front without duplicating it" $
    fmap (view stack) (pushLayer "a" m >>= pushLayer "b" >>= pushLayer "a")
      `shouldSatisfy` either (const False) (== ["a","b"])
  it "removes a middle layer without reordering its neighbors" $ do
    let active = mkLayerStack [("a" :: Text, [(KeyA, 1 :: Int)]), ("b", []), ("c", [])]
               & stack .~ ["a", "b", "c"]
    fmap (view stack) (popLayer "b" active)
      `shouldSatisfy` either (const False) (== ["a", "c"])
  it "distinguishes inactive and unknown layers" $ do
    popLayer "a" m `shouldSatisfy` \case Left (LayerNotOnStack "a") -> True; _ -> False
    popLayer "c" m `shouldSatisfy` \case Left (LayerDoesNotExist "c") -> True; _ -> False
    pushLayer "c" m `shouldSatisfy` \case Left (LayerDoesNotExist "c") -> True; _ -> False

  let layersAB = mkLayerStack [("a", [(KeyA, emitB KeyA)]), ("b", [(KeyB, emitB KeyB)])]
      withLayers :: (K.Keymap -> RIO LogFunc ()) -> IO ()
      withLayers = runRIO mempty . runContT (K.mkKeymap "a" layersAB)
  it "matches a model of overlay membership and base changes" $
    property $ \ops -> withLayers $ \km -> do
      let step (base, active) (isA, changeBase, push) = do
            let n = if isA then "a" else "b"
                operation | changeBase = SetBaseLayer n
                          | push = PushLayer n
                          | otherwise = PopLayer n
                base' = if changeBase then n else base
                active' | changeBase = active
                        | push = n : filter (/= n) active
                        | otherwise = filter (/= n) active
            K.layerOp km operation
            actual <- mapM (K.lookupKey km) [KeyA, KeyB]
            liftIO $ map isJust actual `shouldBe` map (`elem` (base':active')) ["a","b"]
            pure (base',active')
      foldM_ step ("a",[]) (ops :: [(Bool,Bool,Bool)])
  forM_ [("push",PushLayer), ("pop",PopLayer), ("set base",SetBaseLayer),
         ("lock",ToggleLock . Just)] $ \(name,operation) ->
    it ("rejects an unknown layer: " <> name) $
      withLayers (\km -> K.layerOp km (operation "missing"))
        `shouldThrow` \case LayerDoesNotExist n -> n == ("missing" :: Text); _ -> False

  it "retains independent press state across overlays and base changes" $ do
    let layers = mkLayerStack [("base", [(KeyA, emitB KeyB)]),
                               ("other", [(KeyA, emitB KeyC)]), ("empty", [])]
    states <- runRIO (mempty :: LogFunc) $ runContT (K.mkKeymap "base" layers) $ \km -> do
      let pressA = K.lookupKey km KeyA >>= traverse (`runBEnv` Press)
          pressed = fmap isJust <$> pressA
      a <- pressed
      K.layerOp km (PushLayer "empty")
      b <- pressed
      K.layerOp km (PushLayer "other")
      c <- pressed
      K.layerOp km (PushLayer "empty")
      K.lookupKey km KeyA >>= traverse_ (`runBEnv` Release)
      K.layerOp km (PopLayer "other")
      d <- pressed
      K.layerOp km (SetBaseLayer "other")
      e <- pressed
      missing <- K.lookupKey km KeyB
      pure ([a,b,c,d,e], isNothing missing)
    states `shouldBe` (map Just [True,False,True,False,True], True)

  it "only runs actions on switch transitions, initially released" $ property $ \xs -> do
    b <- initBEnv (emitB KeyA) KeyA
    let switches = map (\down -> if down then Press else Release) xs
    actual <- mapM (runBEnv b) switches
    map isJust actual `shouldBe` zipWith (/=) switches (Release:switches)

  it "accepts exactly one transition for concurrent identical events" $ do
    b <- initBEnv (emitB KeyA) KeyA
    forM_ [Press, Release, Press, Release] $ \s -> do
      results <- replicateConcurrently 32 (runBEnv b s)
      length (catMaybes results) `shouldBe` 1

  it "shares state across concurrent first lookups, but not across keymaps" $ do
    let layers = mkLayerStack [("base", [(KeyA, emitB KeyB)])]
        check = runContT (K.mkKeymap "base" layers) $ \km ->
          replicateConcurrently 32 $ do
            b <- K.lookupKey km KeyA
            traverse (fmap isJust . flip runBEnv Press) b
    replicateM_ 2 $ do
      results <- check
      results `shouldMatchList` (Just True : replicate 31 (Just False))
