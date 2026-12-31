{-|
Module      : KMonad.Args
Description : How to parse arguments and config files into an AppCfg
Copyright   : (c) David Janssen, 2019
License     : MIT

Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : non-portable (MPTC with FD, FFI to Linux-only c-code)

-}
module KMonad.Args
  ( getCmd, loadConfig, loadRuntime, Cmd, HasCmd(..))
where

import KMonad.Prelude
import KMonad.App.Types
import KMonad.Args.Cmd
import KMonad.Args.Joiner
import KMonad.Args.Parser
import KMonad.Args.Types
import KMonad.Keyboard (LMap)
import KMonad.Model.Button (Button)
import qualified RIO.FilePath as Path

--------------------------------------------------------------------------------
--

-- | Parse a configuration file into a 'AppCfg' record
loadConfig :: HasLogFunc e => Cmd -> RIO e AppCfg
loadConfig cmd = fst <$> loadRuntime cmd

-- Keep the startup declarations for checking reloads. DefSetting's Eq
-- compares only constructors, so compare the full parsed representation.
loadRuntime :: HasLogFunc e => Cmd -> RIO e (AppCfg, RIO e (LMap Button))
loadRuntime cmd = do
  (cgt, original) <- readConfig cmd
  cfg <- devices cmd cgt
  let features c = [_needsHistory c, _needsPointer c, _needsFlow c, _needsQuickTap c,
                    _needsSwap c, _needsKeyLock c, _needsLeader c, _needsOneShot c,
                    isJust (_overridePlan c)]
      reload = do
        (next, declarations) <- readConfig cmd
        unless (original == declarations) $
          throwString "Restart required for changes outside layers and their aliases"
        unless (_fstL next == _fstL cgt && and (zipWith (<=) (features next) (features cgt))) $
          throwString "Restart required for changed first layer or new runtime features"
        evaluate (_km next)
  pure (cfg,reload)

readConfig :: HasLogFunc e => Cmd -> RIO e (CfgToken, String)
readConfig cmd = do

  tks <- loadTokens (cmd^.cfgFile)      -- This can throw a ParseError
  let relative (KDefAutocorrect (Just name) stops entries) =
        let path = Path.takeDirectory (cmd^.cfgFile) Path.</> unpack name
        in KDefAutocorrect (Just (pack path)) stops entries
      relative expr = expr
      -- The Linux post-init script runs in a shell before the input
      -- loop starts. Reserve the same streams as for command buttons.
      reserve (SOToken (KUinputSink name (Just script)))
        | cmd^.controlStdin = redirect "exec </dev/null >&2\n"
        | cmd^.statusJson = redirect "exec >&2\n"
        where redirect prefix = SOToken (KUinputSink name (Just (prefix <> script)))
      reserve setting = setting
      configured = joinCLI cmd (map relative tks)
  cgt <- joinConfigIO (configured & traverse._KDefCfg.traverse %~ reserve)
  let fixed KDefLayer{} = False
      fixed KDefAlias{} = isJust (_combos cgt)
      fixed _ = True
  pure (cgt, show (filter fixed tks))

devices :: HasLogFunc e => Cmd -> CfgToken -> RIO e AppCfg
devices cmd cgt = do
  -- Try loading the sink and src
  lf  <- view logFuncL
  snk <- liftIO . _snk cgt $ lf
  src <- liftIO . _src cgt $ lf

  -- Emit the release of <Enter> if requested

  -- Assemble the AppCfg record
  pure $ AppCfg
    { _keySinkDev   = snk
    , _keySourceDev = src
    , _keymapCfg    = _km      cgt
    , _firstLayer   = _fstL    cgt
    , _fallThrough  = _flt     cgt
    , _allowCmd     = _allow   cgt
    , _startDelay   = _strtDel cmd
    , _keyOutDelay  = fromIntegral <$> _ksd cgt
    , _comboCfg     = _combos cgt
    , _trackOutput  = _needsHistory cgt
    , _overrideCfg  = _overridePlan cgt
    , _trackFlow    = _needsFlow cgt
    , _trackQuickTap = _needsQuickTap cgt
    , _swapEnabled = _needsSwap cgt
    , _keyLockEnabled = _needsKeyLock cgt
    , _leaderEnabled = _needsLeader cgt
    , _layerRulesCfg = _layerRules cgt
    , _oneShotEnabled = _needsOneShot cgt
    , _autocorrectCfg = _corrections cgt
    , _repeatIgnoreCfg = _repeatIgnore cgt
    }


-- | Join the options given from the command line with the one read from the
-- configuration file.
-- This does not yet throw any kind of exception, as we are simply inserting the
-- given options into every 'KDefCfg' block that we see.
joinCLI :: Cmd -> [KExpr] -> [KExpr]
joinCLI cmd = traverse._KDefCfg %~ insertCliOption cliList
 where
  -- | All options and flags that were given on the command line.
  cliList :: DefSettings
  cliList = catMaybes $
       map flagToMaybe [cmd^.cmdAllow, cmd^.fallThrgh]
    <> [cmd^.iToken, cmd^.oToken, cmd^.cmpSeq, cmd^.cmpSeqDelay, cmd^.keySeqDelay, cmd^.implArnd]

  -- | Convert command line flags to a 'Maybe' type, where the non-presence, as
  -- well as the default value of a flag will be interpreted as @Nothing@
  flagToMaybe :: DefSetting -> Maybe DefSetting
  flagToMaybe = \case
    SAllowCmd    b -> if b then Just (SAllowCmd    b) else Nothing
    SFallThrough b -> if b then Just (SFallThrough b) else Nothing
    _              -> Nothing

  -- | Insert all command line options, potentially overwriting already existing
  -- options that were given in the configuration file. This is a paramorphism
  insertCliOption :: DefSettings -> DefSettings -> DefSettings
  insertCliOption cliSettings cfgSettings =
    foldr (\s cfgs ->
             if   s `elem` cfgs
             then map (\x -> if s == x then s else x) cfgs
             else s : cfgs)
          cfgSettings
          cliSettings
