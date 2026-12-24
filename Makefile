.PHONY: compile rel test ct bench clean distclean prod devpkg prodpkg packages release release-sync
REBAR=./rebar3

VSN  := $(shell git describe --always --tags)
DIST := dist

## Packages bundle a platform-specific ERTS, so encode the build host's OS and
## CPU in the artifact name (e.g. darwin-arm64, linux-x86_64).  Native build
## only — these reflect the machine you run `make` on, not a cross-target.
OS       := $(shell uname -s | tr '[:upper:]' '[:lower:]')
ARCH     := $(shell uname -m)
PLATFORM := $(OS)-$(ARCH)

DEV_PKG  := erlbutt-dev-$(VSN)-$(PLATFORM).tar.gz
PROD_PKG := erlbutt-prod-$(VSN)-$(PLATFORM).tar.gz

## Target repo for `gh` (passed as -R, so it works regardless of how the git
## remote is named or whether its URL uses an SSH host alias).
GH_REPO  ?= cmoid/erlbutt

## Packaging post-step: on macOS the NIFs link Homebrew libraries by absolute
## path, which no amount of bundling ERTS fixes; this copies them in and
## repoints them at @loader_path.  It rewrites the tarball rather than the
## assembled release because `rebar3 tar` re-copies every app dir, discarding
## anything written into _build/<profile>/rel/ beforehand.  No-op off macOS.
VENDOR   := ./scripts/vendor-macos-dylibs.sh

## Plugin source trees to build into the release's plugins/ (see
## scripts/stage-plugins.sh).  ssb_git when it is checked out beside this
## tree; PLUGINS= for a package with none.
PLUGINS ?= $(wildcard ../ssb_git)
export PLUGINS

compile:
	$(REBAR) compile

clean:
	$(REBAR) clean

distclean: clean
	rm -rf $(DIST)

## -o (overwrite), NOT -n: an interrupted run leaves a truncated file behind,
## and -n would skip it on every run after, so the suite stays red until you
## delete testdata/ by hand.  -n and -o together are contradictory; -n wins.
test: compile
	unzip -o test/testdata.zip
	$(REBAR) eunit
	rm -Rf testdata

ct:  compile
	$(REBAR) ct --sname erlbutt_ct

## Ingest benchmark (bench/erlbutt_bench_SUITE.erl): stage-by-stage cost of
## storing a received message.  Not part of `ct`.  BENCH_FEEDS=<feeds dir>
## runs it on real messages read from a store (read only); see the suite
## for the other knobs.
bench: compile
	$(REBAR) ct --dir bench --sname erlbutt_bench

rel: compile
	$(REBAR) release

prod: compile
	$(REBAR) as prod release

## Distributable developer package: bundled ERTS, debug beams, source, and the
## GUI/tooling apps for live development with maxbutt (which ships separately).
devpkg: compile
	$(REBAR) as devpkg tar
	@mkdir -p $(DIST)
	@$(VENDOR) $$(ls -t _build/devpkg/rel/ssb/ssb-*.tar.gz | head -1) $(DIST)/$(DEV_PKG)
	@cd $(DIST) && shasum -a 256 $(DEV_PKG) > $(DEV_PKG).sha256
	@echo "==> $(DIST)/$(DEV_PKG)"

## Production package: bundled ERTS, stripped beams, no source, no GUI stack.
prodpkg: compile
	$(REBAR) as prod tar
	@mkdir -p $(DIST)
	@$(VENDOR) $$(ls -t _build/prod/rel/ssb/ssb-*.tar.gz | head -1) $(DIST)/$(PROD_PKG)
	@cd $(DIST) && shasum -a 256 $(PROD_PKG) > $(PROD_PKG).sha256
	@echo "==> $(DIST)/$(PROD_PKG)"

packages: devpkg prodpkg

## Releases are published on SSB first and mirrored to GitHub
## (scripts/release.sh; doc/research/git-over-ssb.md, "Releases").
##
##   make release        build this host's packages, publish every package
##                       for the tag in $(DIST) on SSB (a git-release, or a
##                       git-release-asset for platforms added later), then
##                       create or update the GitHub release to match.
##   make release-sync   only the GitHub half: after `git ssb release
##                       withdraw|reinstate`, or to retry a failed upload.
##
## Before: write doc/release-notes/<tag>.md and commit it (the notes are read
## from the tag), tag, and push the tag to $(REMOTE) and then $(GH_REMOTE).
## Builds from another machine are copied into $(DIST) with their .sha256 and
## published from here: one node, one identity.  Needs gh (authenticated) and
## `git ssb` on PATH, with the node running.
##
## SKIP_BUILD=1 publishes what is in $(DIST); FORCE=1 replaces an asset whose
## contents differ; GH_DRY_RUN=1 prints the gh commands instead of running them.
REMOTE    ?= origin
GH_REMOTE ?= gh
RELEASE_ENV = REMOTE=$(REMOTE) GH_REMOTE=$(GH_REMOTE) GH_REPO=$(GH_REPO) DIST=$(DIST) MAKE=$(MAKE)

release:
	@$(RELEASE_ENV) ./scripts/release.sh publish

release-sync:
	@$(RELEASE_ENV) ./scripts/release.sh sync

all:  clean compile test prod
