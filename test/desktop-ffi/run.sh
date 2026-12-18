#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
for os in Mac Windows; do
  mkdir "$tmp/$os"
  flags=()
  if [[ $os == Mac ]]; then
    flags=(-DTEST_MAC -optc-DTEST_MAC)
  fi
  cabal exec -- ghc --make -threaded -optc-fPIC -package kmonad -XNoImplicitPrelude \
    -XTemplateHaskell -XOverloadedStrings -XLambdaCase -XTypeApplications \
    -XMultiWayIf -XMultiParamTypeClasses -XFunctionalDependencies \
    -XFlexibleInstances -XFlexibleContexts "${flags[@]}" \
    -outputdir "$tmp/$os" -o "$tmp/$os/check" test/desktop-ffi/{Main.hs,stub.c} \
    src/KMonad/Keyboard/IO/"$os"/*{Source,Sink}.hs
  timeout 15 "$tmp/$os/check"
done
