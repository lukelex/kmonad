#!/usr/bin/env bash
set -euo pipefail

version=${1:?Usage: bash packaging/arch/release.sh X.Y.Z}
repo=lukelex/kmonad
[[ $version =~ ^[0-9]+\.[0-9]+\.[0-9]+$ && $(uname -m) == x86_64 ]] ||
    { echo 'Expected X.Y.Z on x86_64' >&2; exit 1; }
commit=$(git rev-parse "refs/tags/$version^{commit}")
[[ $commit == "$(gh api "repos/$repo/commits/$version" --jq .sha)" ]] ||
    { echo 'Local and remote tags differ' >&2; exit 1; }
[[ $(gh release view "$version" -R "$repo" --json isDraft --jq .isDraft) == true ]] ||
    { echo 'Expected a draft release' >&2; exit 1; }

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/source" "$work/verify"
git archive "$commit" | tar -x -C "$work/source"
[[ $(awk '/^version:/ {print $2; exit}' "$work/source/kmonad.cabal") == "$version" ]] ||
    { echo 'Cabal version differs from tag' >&2; exit 1; }
image=$(docker build -q -f "$work/source/ci/Dockerfile.linux" "$work/source")
cp packaging/arch/PKGBUILD.in "$work/"
cd "$work"
binary=kmonad-$version-linux-x86_64
docker run --rm --entrypoint cat "$image" /output/kmonad > "$binary"
file "$binary" | grep -F 'x86-64' | grep -F 'statically linked'
cp source/LICENSE source/startup/kmonad@.service .
digest() { sha256sum "$1" | cut -d' ' -f1; }
sed -e "s/@VERSION@/$version/" -e "s/@BINARY@/$(digest "$binary")/" \
    -e "s/@LICENSE@/$(digest LICENSE)/" -e "s/@SERVICE@/$(digest kmonad@.service)/" \
    PKGBUILD.in > PKGBUILD
PKGDEST="$work" SRCDEST="$work" PKGEXT=.pkg.tar.zst makepkg
package=kmonad-bin-$version-1-x86_64.pkg.tar.zst
bsdtar -xf "$package" usr/bin/kmonad
cmp "$binary" usr/bin/kmonad
usr/bin/kmonad --version
usr/bin/kmonad source/keymap/tutorial.kbd --dry-run
sha256sum "$binary" "$package" > SHA256SUMS
assets=("$binary" "$package" SHA256SUMS PKGBUILD)
gh release upload "$version" -R "$repo" "${assets[@]}"
for asset in "${assets[@]}"; do
    gh release download "$version" -R "$repo" -p "$asset" -D verify
    cmp "$asset" "verify/$asset"
done
echo "sudo pacman -U https://github.com/$repo/releases/download/$version/$package"
