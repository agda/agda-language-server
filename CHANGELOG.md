# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

## Unreleased

### Added
- banacorn/agda-mode-vscode#479: Send whether irrelevant arguments are shown, as the third flag of `ResponseStatus`.

### Fixed
- Encode highlighting in temporary files as UTF-8 only once, so non-ASCII paths and error messages in it are no longer garbled.
- Name the metas that block constraints as Agda does, without a module hash, in Show Constraints and in the constraints of a goal.

## v12 - 2026-12-11

### Added
- #86: Send Agda 2.9's highlighting for imported files, with the file it belongs to.
- #96: Send Agda's highlighting labels on names, literals and keywords in rendered expressions.

### Changed
- #84: Remove `ResponseMimer`, which no Agda version sends.

### Fixed
- #85: Apply command-line options that change after startup, from the next command on.
- #97, #98: Give names in rendered expressions their real kinds on Agda 2.7, 2.8 and 2.9, as agda/agda#9012 does.
- #88, #89, #91, #92, #93, #94: Render expressions, constraints, binders, modalities, ranges and pragmas as Agda prints them, on every supported Agda version.
- #83: Let parallel tests copy the same fixture on Windows without a lock conflict.
- #87: Make the macOS library audit independent of Homebrew, and retry the WASM index update.

## v11 - 2026-11-20

### Added
- #73: Support Agda-2.9.0. Releases include its native binaries; there is no 2.9.0 WASM build.

### Removed
- Agda-2.6.4.3 is no longer supported, and no 2.6.4.3 binaries are built.

### Fixed
- #78: Make the response checkpoint check atomic with completion, so a command can no longer hang without sending `ResponseEnd`.

## v10 - 2026-11-15

### Added
- #68: Cache the hover's load and reuse it until its inputs change; add `--no-hover-cache` to load the file for every hover.
- A cache-only CI mode that skips ALS builds and tests, and a scheduled refresh of the shared caches every three days.

### Changed
- #68: Keep decoded modules on reload, except the changed ones.
- Run all native Linux jobs on `ubuntu-24.04`, and fail the Linux artifact check if it needs glibc above 2.38.
- Document the Ubuntu binaries' arch, glibc and system libraries, and point users of other distros to building from source.

### Fixed
- #66: Register the parsed backends so `Cmd_compile` finds the GHC backend, including when Agda options fail to parse.
- #68: Keep module parameters in hovers after an `.agdai` load, and print the hover type inside `atTopLevel`.
- Let tar restore the root-owned Linux toolchain cache.

## v9 - 2026-10-27

### Changed
- Move artifact-level checks off `build-and-test` onto a separate `verify-native-artifact` matrix that consumes the packaged release artifacts, and run it for every artifact that built, even if another build failed.
- Run `build-wasm` on every trigger `build-and-test` runs on.
- Check on every platform that the packaged `als` completes a load and loads only libraries from its own archive or the OS.
- Build the arm64 macOS artifact on `macos-15`.

### Fixed
- #30: Resolve the bundled data directory relative to the executable's directory, not the executable itself.
- #64: Bundle ICU's MinGW runtime DLLs into the Windows release artifact.
- Let every Agda matrix entry write its own WASM cabal store cache.

## v8 - 2026-09-22

### Added
- Automated release pipeline: `publish-release` now publishes each version to GitHub and Hackage automatically on every `master` push, replacing the previous manual tag push and manual Hackage `workflow_dispatch`.
- #6: Bundle ICU libraries into the Linux release artifact, and run Smoke tests (`als --version`, non-ASCII LSP load) against the packaged release artifact on every platform.

### Changed
- Consolidate `create-release`, `upload-stable-release`, and `upload-dev-release` into a single `publish-dev` job.
- `agda-language-server.cabal` is no longer committed; it is generated from `package.yaml` by `hpack` on every build.
- Derive the reported language server version from `package.yaml` instead of a separately hardcoded constant, and add a test guarding against future drift.
- Increase release-artifact retention from 1 day to 7.
- Various CI caching correctness fixes across the native and WASM toolchains.

### Fixed
- #56: Fix `als --version` reporting the wrong language server version by [@chenrui333](https://github.com/chenrui333).

## v7 - 2026-09-16

### Added
- #48: Support for building a WASI reactor module via a flag by [@andy0130tw](https://github.com/andy0130tw).
- CI workflow to publish releases to Hackage.

### Changed
- Redesign native Stack caching: single-writer, exact-match cache keys for the toolchain and compiled-dependency caches.
- Require exact cache hits for the WASM toolchain and native-utilities (alex/happy) caches.
- Hash the workflow file itself into the compiled-dependency cache key, so changes to the build commands invalidate stale caches.
- Pin `haskell-actions/setup` to a full commit SHA instead of a mutable tag.

### Fixed
- #47: Fix a broken link to the release page by [@xnuk](https://github.com/xnuk).
- Install clang64 ICU and pkgconf on Windows CI builds.
- Fix the WASM `dist-newstyle` cache key to catch gitlink-only submodule bumps.
- Fix alex/happy datadir loss across native-utilities cache restores.
- Restore the ghcup cache before Haskell setup on macOS.
- Pin the `yq` version on Windows to avoid GitHub API rate-limit failures.
- Reuse the ghcup-installed GHC instead of Stack's own copy.
- Stop treating a version print as WASM toolchain validation.
- Drop the invalid `-with-rtsopts` `ghc-options` entry from the library stanza, which caused Hackage to reject package uploads.

## v6 - 2026-04-11

### Added
- Support for Agda-2.8.0.
- WASM build and release artefacts by [@andy0130tw](https://github.com/andy0130tw).
- Development and stable release artefacts for all supported Agda versions: Agda-2.6.4.3, Agda-2.7.0.1, and Agda-2.8.0.
- Separate release artefacts for macOS Apple Silicon and Intel Macs.
- #39: Agda setup support for Agda-2.8.0 by [@andy0130tw](https://github.com/andy0130tw).
- #40: JSON interaction mode response option by [@andy0130tw](https://github.com/andy0130tw).
- #45: Support multiple `+AGDA ... -AGDA` blocks in CLI arguments by [@juliapath](https://github.com/juliapath).
- WASM-specific test target.

### Changed
- Use single-digit language server release tags such as `v6`.
- Drop Agda-2.6.3 support from the release matrix.
- Target Agda-2.6.4.3, Agda-2.7.0.1, and Agda-2.8.0.
- Build supported Agda targets with the GHC 9.10.2 Stack configuration.
- Publish the rolling `dev` prerelease from `master`.
- Replace the retired `macos-13` GitHub Actions runner with `macos-15-intel`.

### Fixed
- #44: Keep WASM RTS options in `package.yaml` so generated Cabal metadata does not drift by [@juliapath](https://github.com/juliapath).
- Fix native and WASM compatibility issues by [@andy0130tw](https://github.com/andy0130tw).
- Fix WASM CI for Agda-2.8.0 by checking out the matching Agda WASM submodule revision.
- Fix WASM dependency resolution by pinning the WASM Cabal package set.
- Fix dev release publishing so native and WASM artefacts are uploaded by the final release job.
- Fix WASM `dist-newstyle` cache restore/save key mismatch.
- Fix unsafe use of `Data.List.head` in rich-text rendering.

## v0.2.7.0.1.5 - 2024-12-18

### Added
- New command line option `--version` and `-V` for printing version information.

## v0.2.7.0.1.4 - 2024-12-6

### Changed
- Target only 3 versions of Agda at a time: Agda-2.7.0.1, Agda-2.6.4.3, and Agda-2.6.3.

## v0.2.7.0.1.3 - 2024-12-5

### Fixed
- Add dummy LSP handlers for `initialized`, `workspace/didChangeConfiguration`, `textDocument/didOpen`, `textDocument/didClose`, `textDocument/didChange`, and `textDocument/didSave` to avoid errors in the client.

## v0.2.7.0.1.2 - 2024-12-4

### Fixed
- Release of artefacts on macOS

## v0.2.7.0.1.1 - 2024-12-4

### Added
- #29: Integration testing for the language server
- Prebuilt binaries for Intel x64 macOS 
- Support for Agda-2.7.0.1

### Changed
- Unfied workflow for building and testing the language server across all platforms

## v0.2.7.0.1.0 - 2024-12-2

### Added
- #22: agda 2.6.4 by [@andreasabel](https://github.com/andreasabel)
- #23: lsp 2 by [@andreasabel](https://github.com/andreasabel)

### Fixed
- Version information of the language server

## v0.2.6.4.0.3 - 2023-12-14

### Fixed
- #15: Add missing handlers for `lsp` methods.
- #24: Fix the encoding of binaries built on GitHub Actions.
- Patch path to the "data" directory when the executable is built on GitHub Actions.

## v0.2.6.4.0.0 - 2023-12-12

### Changed
- Embed Agda-2.6.4.
- Builds with `lsp` < 1.7 on GHC 9.2 (LTS 20.26),
  and with Cabal also on 9.4 and 9.6.

### Added
- Build flag `Agda-2-6-3` to embed Agda-2.6.3 rather than 2.6.4.


## v0.2.6.3.0 - 2023-11-23

### Changed
- Embed Agda-2.6.3.
- Builds with `lsp` < 1.7 on GHC 8.10 (LTS 18.28), 9.0 (LTS 19.33), and 9.2 (LTS 20.26),
  and with Cabal also on 9.4 and 9.6.

### Added
- Build flag `Agda-2-6-2-2` to embed Agda-2.6.2.2 rather than 2.6.3.


## v0.2.6.2.2.1 - 2023-11-21

### Added

- Building with `lsp-1.6`.
  Builds with `lsp` < 1.7 on GHC 8.10 (LTS 18.28), 9.0 (LTS 19.33), and 9.2 (LTS 20.26).


## v0.2.6.2.2 - 2023-11-21

### Changed

- Embed Agda-2.6.2.2.
- Versioning scheme: _x.a.b.c.d.y_ where _a.b.c.d_ is the 4-digit Agda version (2.6.2.2), _x_ is 0 but may be bumped for revolutionary changes to the agda-language-server, and _y_ is for patch releases.
- Builds with `lsp` < 1.5 on GHC 8.10 (LTS 18.28) and 9.0 (LTS 19.33).


## v0.2.1 - 2021-10-25

No changes.


## v0.2.0 - 2021-10-22

### Fixed
- #2: Allow user to supply command-line options via agda-mode


## v0.1.4 - 2021-10-04

### Fixed
- Resume sending HighlightingInfos to agda-mode


## v0.1.3 - 2021-10-04

### Fixed
- Include DLLs in the bundle


## v0.1.2 - 2021-10-03

### Fixed
- #5: Connection Error
