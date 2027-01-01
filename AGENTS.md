# Releases

Every stable `lukelex/kmonad` GitHub release must ship `kmonad-bin` for Arch
Linux x86_64 and the standalone static Linux executable.

1. Verify the release commit and Cabal version, push the exact `X.Y.Z` tag
   to `lukelex/kmonad`, then create a GitHub release draft for that tag.
2. On an x86_64 Arch host with Docker, base-devel and authenticated `gh`, run
   `bash packaging/arch/release.sh X.Y.Z` from the repository root. It builds
   from the tag, tests the packaged executable and uploads four assets.
3. Include the versioned `sudo pacman -U` download command in the release
   notes and update `doc/installation.md`. Publish only after verification
   succeeds. If blocked, report the missing assets and leave the draft open.

Never replace published binaries in place. For a packaging-only correction,
bump `pkgrel` and keep the released executable unchanged.

## Release wiki checklist

Every release must include a matching update to the separate GitHub wiki
(`git@github.com:lukelex/kmonad.wiki.git`). Prepare the update from the
verified tag while the release is a draft. After publication, push the wiki
and verify its remote HEAD before reporting the release as complete.

- Update Home, Installation, Versions, Roadmap, Feature Guide, CLI options,
  sidebar navigation and any affected guides. Add pages for new workflows.
- Match the release version, commit, supported platforms, asset names and
  installation commands. Pin current source links to the tag. Preserve
  historical versions and “available since” entries.
- Check internal links, release downloads and examples. Remove stale
  “unreleased” labels for shipped features. If the wiki cannot be updated
  or verified, report the blocker and the outstanding pages explicitly.
