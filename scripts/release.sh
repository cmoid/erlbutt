#!/bin/sh
# SPDX-License-Identifier: GPL-2.0-only
#
# Copyright (C) 2026 Commonwealth of Scuttlebutt
#
# scripts/release.sh publish | sync — releases on SSB first, GitHub as a
# mirror (doc/research/git-over-ssb.md, "Releases").  Run by `make release`
# and `make release-sync`.
#
#   publish  Build this machine's packages, then publish every package for
#            the tag found in $DIST on SSB — a git-release the first time,
#            a git-release-asset for platforms added later — and mirror the
#            release to GitHub.  Builds from other machines are copied into
#            $DIST first: one node, one identity, so every build of a
#            release is published from the author's node.
#   sync     Make the GitHub release match the SSB one: its assets, its
#            notes, and a withdrawal notice while it is withdrawn.  Run
#            after `git ssb release withdraw` or `reinstate`.
#
# The notes are doc/release-notes/<tag>.md AS COMMITTED IN THE TAG, read
# with `git show <tag>:<path>`, so a release says what was tagged whatever
# the working tree holds.
#
# The GitHub release carries the same packages, their .sha256 files, the
# notes with a footer naming the SSB message, and <product>-<tag>.release.json:
# the release's messages as signed (the git-release and the asset and edit
# messages that count for it), which lets a download from GitHub be checked
# against the author's feed key without a node (ssb_git's
# tools/verify-release).
#
# Environment (the Makefile passes its variables through):
#   TAG          the tag (default: the one at HEAD)
#   REMOTE       the SSB remote (origin)
#   GH_REMOTE    the git remote of the GitHub mirror (gh)
#   GH_REPO      owner/name for gh (cmoid/erlbutt)
#   DIST         where packages are (dist)
#   PRODUCT      package name prefix (erlbutt)
#   NOTES_PATH   notes file in the tag (doc/release-notes/$TAG.md)
#   SKIP_BUILD=1 publish what is in $DIST without building
#   FORCE=1      replace a published asset whose contents differ
#   GH_DRY_RUN=1 print the gh commands that would change GitHub instead of
#                running them, and check the mirror's tag with
#                `git ls-remote $GH_REMOTE` instead of the GitHub API
set -eu

REMOTE=${REMOTE:-origin}
GH_REMOTE=${GH_REMOTE:-gh}
GH_REPO=${GH_REPO:-cmoid/erlbutt}
DIST=${DIST:-dist}
PRODUCT=${PRODUCT:-erlbutt}
SKIP_BUILD=${SKIP_BUILD:-}
FORCE=${FORCE:-}
GH_DRY_RUN=${GH_DRY_RUN:-}

die() { echo "release: $*" >&2; exit 1; }
say() { echo "==> $*" >&2; }

# A command that changes GitHub: run it, or under GH_DRY_RUN print it.
gh_change() {
    if [ -n "$GH_DRY_RUN" ]; then
        printf 'DRY RUN: gh' >&2
        for a in "$@"; do printf " '%s'" "$a" >&2; done
        printf '\n' >&2
    else
        gh "$@"
    fi
}

sha256_of() { shasum -a 256 "$1" | cut -d' ' -f1; }

# --- the tag ---------------------------------------------------------------
resolve_tag() {
    if [ -z "${TAG:-}" ]; then
        TAG=$(git describe --exact-match --tags HEAD 2>/dev/null) || die \
            "HEAD is not at a tag. Write doc/release-notes/<tag>.md, commit, then:
  git tag -a v0.4.0 -m 'erlbutt v0.4.0' && git push $REMOTE v0.4.0 && git push $GH_REMOTE v0.4.0"
    fi
    NOTES_PATH=${NOTES_PATH:-doc/release-notes/$TAG.md}
    LOCAL=$(git rev-parse --verify --quiet "refs/tags/$TAG") || die "no tag $TAG here"
}

# The tag must be published on SSB, then on the mirror, with this value.
check_pushed() {
    ssb=$(git ls-remote "$REMOTE" "refs/tags/$TAG" | cut -f1)
    [ -n "$ssb" ] || die "tag $TAG is not on $REMOTE: git push $REMOTE $TAG"
    [ "$ssb" = "$LOCAL" ] || die "tag $TAG is $LOCAL here but $ssb on $REMOTE"
    if [ -n "$GH_DRY_RUN" ]; then
        mirror=$(git ls-remote "$GH_REMOTE" "refs/tags/$TAG" | cut -f1)
    else
        mirror=$(gh api "repos/$GH_REPO/git/ref/tags/$TAG" --jq .object.sha 2>/dev/null || true)
    fi
    [ -n "$mirror" ] || die "tag $TAG is not on the mirror: git push $GH_REMOTE $TAG (after $REMOTE)"
    [ "$mirror" = "$LOCAL" ] || die "tag $TAG is $LOCAL here but $mirror on the mirror"
}

# --- packages --------------------------------------------------------------
# This tag's packages in $DIST, strictly named, one per line.  A looser
# glob would take erlbutt-prod-v0.3.0-16-g0bf1641-… for v0.3.0.
packages() {
    tag_re=$(printf '%s' "$TAG" | sed 's/[.]/\\./g')
    ls "$DIST" 2>/dev/null \
        | grep -E "^$PRODUCT-(dev|prod)-$tag_re-[a-z0-9]+-[a-z0-9_]+\.tar\.gz\$" \
        || true
}

# Each package must match its .sha256, as made by `make packages`.
check_packages() {
    for p in $1; do
        [ -f "$DIST/$p.sha256" ] || die "$DIST/$p has no .sha256 beside it"
        (cd "$DIST" && shasum -a 256 -c "$p.sha256" >/dev/null) \
            || die "$DIST/$p does not match its .sha256"
    done
}

# --- publish ---------------------------------------------------------------
publish() {
    resolve_tag
    check_pushed
    notes=$(mktemp)
    trap 'rm -f "$notes"' EXIT
    git show "$TAG:$NOTES_PATH" > "$notes" 2>/dev/null || die \
        "no $NOTES_PATH in tag $TAG: release notes are committed before tagging"
    [ -s "$notes" ] || die "$NOTES_PATH is empty in tag $TAG"

    if [ -z "$SKIP_BUILD" ]; then
        ${MAKE:-make} packages
    fi
    pkgs=$(packages)
    [ -n "$pkgs" ] || die "no $PRODUCT-{dev,prod}-$TAG-<os>-<arch>.tar.gz in $DIST"
    check_packages "$pkgs"

    if published=$(git ssb release show "$TAG" --remote "$REMOTE" --print assets 2>/dev/null); then
        add=
        for p in $pkgs; do
            have=$(printf '%s\n' "$published" | awk -v n="$p" '$1 == n { print $2 }')
            if [ -z "$have" ]; then
                add="$add $DIST/$p"
            elif [ "$have" != "$(sha256_of "$DIST/$p")" ]; then
                [ -n "$FORCE" ] || die "$p is already published with other contents (FORCE=1 replaces it)"
                add="$add $DIST/$p"
            fi
        done
        if [ -n "$add" ]; then
            say "adding to the SSB release of $TAG:$add"
            # shellcheck disable=SC2086  # $add is a list of paths without spaces
            git ssb release add "$TAG" --remote "$REMOTE" $add >/dev/null
        else
            say "the SSB release of $TAG already has every package here"
        fi
    else
        say "publishing the SSB release of $TAG"
        # shellcheck disable=SC2046,SC2086
        git ssb release "$TAG" --remote "$REMOTE" --title "$PRODUCT $TAG" \
            --notes "$notes" $(for p in $pkgs; do printf '%s ' "$DIST/$p"; done) >/dev/null
    fi
    sync
}

# --- sync ------------------------------------------------------------------
sync() {
    [ -n "${TAG:-}" ] || resolve_tag
    show() { git ssb release show "$TAG" --remote "$REMOTE" --print "$1"; }
    id=$(show id) || die "no SSB release of $TAG: make release publishes one"
    assets=$(show assets)
    reason=$(show reason)
    json="$DIST/$PRODUCT-$TAG.release.json"
    mkdir -p "$DIST"
    show json > "$json"
    author=$(python3 -I -c 'import json,sys; print(json.load(open(sys.argv[1]))[0]["value"]["author"])' "$json")
    repo=$(git remote get-url "$REMOTE")

    # Every current asset, here and as published; one missing from $DIST
    # (published from another checkout) is fetched from SSB.
    files=
    for name in $(printf '%s\n' "$assets" | cut -d' ' -f1); do
        want=$(printf '%s\n' "$assets" | awk -v n="$name" '$1 == n { print $2 }')
        if [ ! -f "$DIST/$name" ]; then
            say "fetching $name from SSB"
            git ssb release download "$repo" "$TAG" --name "$name" --dir "$DIST" --force >/dev/null
        fi
        [ "$(sha256_of "$DIST/$name")" = "$want" ] || die "$DIST/$name is not the published $name"
        [ -f "$DIST/$name.sha256" ] || (cd "$DIST" && shasum -a 256 "$name" > "$name.sha256")
        files="$files $DIST/$name $DIST/$name.sha256"
    done
    files="$files $json"

    ghnotes="$DIST/$PRODUCT-$TAG.github-notes.md"
    {
        if [ -n "$reason" ]; then
            printf '> **Withdrawn:** %s\n\n' "$reason"
        fi
        show notes
        printf '\n\n---\n\n'
        printf 'Published on Secure Scuttlebutt as `%s` by `%s`, in `%s`.\n\n' "$id" "$author" "$repo"
        printf '`%s` holds the release'"'"'s messages as signed: they name the sha256 of\n' "$(basename "$json")"
        printf "every file here, and the feed's key signs them. To check a download\n"
        printf 'without a node, using ssb_git'"'"'s `tools/verify-release`:\n\n'
        printf '    node verify-release.js --author %s %s FILE...\n\n' "$author" "$(basename "$json")"
        printf 'With erlbutt and its ssb_git plugin: `git ssb release download %s %s`.\n' "$repo" "$TAG"
    } > "$ghnotes"

    if gh release view "$TAG" -R "$GH_REPO" >/dev/null 2>&1; then
        say "updating the GitHub release of $TAG"
        gh_change release edit "$TAG" -R "$GH_REPO" --title "$PRODUCT $TAG" --notes-file "$ghnotes"
        have=$(gh release view "$TAG" -R "$GH_REPO" --json assets --jq '.assets[].name')
        up=
        for f in $files; do
            if [ -n "$FORCE" ] || ! printf '%s\n' "$have" | grep -qxF "$(basename "$f")"; then
                up="$up $f"
            fi
        done
        # the json always: a withdrawal does not change it, but a replaced asset does
        case " $up " in *" $json "*) ;; *) up="$up $json" ;; esac
        # shellcheck disable=SC2086
        gh_change release upload "$TAG" -R "$GH_REPO" --clobber $up
    else
        say "creating the GitHub release of $TAG"
        # shellcheck disable=SC2086
        gh_change release create "$TAG" -R "$GH_REPO" --verify-tag \
            --title "$PRODUCT $TAG" --notes-file "$ghnotes" $files
    fi
    say "$TAG: SSB $id, mirrored to $GH_REPO${GH_DRY_RUN:+ (dry run)}"
}

case "${1:-}" in
    publish) publish ;;
    sync)    sync ;;
    *)       echo "usage: scripts/release.sh publish | sync" >&2; exit 2 ;;
esac
