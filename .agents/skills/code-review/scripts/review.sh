#!/usr/bin/env bash
# Run from the repository root. This helper never stages files or commits.
set -euo pipefail

fail() { printf '%s\n' "$*" >&2; exit 1; }
usage() {
    fail 'Usage: review.sh staged [BASE] | committed BASE | ready START TREE | verify START TREE
Append -- PATH... for literal repository-relative files or directories.'
}
command_line() { printf ' %q' "$@"; printf '\n'; }

mode=${1:-}
case "$mode" in
    staged|committed)
        shift
        if [[ $# -gt 0 && $1 != -- ]]; then
            base=$1
            shift
        elif [[ $mode == staged ]]; then
            base=HEAD
        else
            usage
        fi
        base=$(git rev-parse --verify --end-of-options "$base^{commit}")
        ;;
    ready|verify)
        [[ $# -ge 3 ]] || usage
        start=$2
        tree=$3
        shift 3
        for id in "$start" "$tree"; do
            [[ $id =~ ^[0-9a-f]{40}([0-9a-f]{24})?$ ]] || fail 'Use the full pinned object IDs.'
        done
        ;;
    *) usage ;;
esac
if (( $# )); then
    [[ $1 == -- && $# -gt 1 ]] || usage
    shift
fi

head=$(git rev-parse --verify HEAD)
case "$mode" in
    ready)
        [[ $head == "$start" ]] || fail 'HEAD changed since implementation started.'
        [[ $(git write-tree) == "$tree" ]] || fail 'The index differs from the reviewed tree.'
        git --literal-pathspecs diff --quiet -- "$@" || fail 'The working tree differs from the index in the reviewed paths.'
        git status --short
        exit 0
        ;;
    verify)
        [[ $(git rev-parse --verify "$head^1") == "$start" ]] || fail 'Unexpected commit parent.'
        git --literal-pathspecs diff --exit-code "$tree" "$head" -- "$@"
        if (( $# )); then
            # Outside the reviewed paths, the commit must match its parent.
            excluded=()
            for path in "$@"; do
                excluded+=(":(exclude,literal)$path")
            done
            git diff --exit-code --name-status "$start" "$head" -- "${excluded[@]}" ||
                fail 'The commit changed paths outside the review.'
        fi
        printf 'Verified commit %s against tree %s\n' "$head" "$tree"
        git status --short
        exit 0
        ;;
    staged)
        target=$(git write-tree)
        revisions=("$base" "$target")
        git status --short
        ;;
    committed)
        target=$head
        revisions=("$base...$head")
        ;;
esac

printf 'Base: %s\nHEAD: %s\nReview target: %s\n' "$base" "$head" "$target"
if git --literal-pathspecs diff --stat --exit-code "${revisions[@]}" -- "$@"; then
    fail 'Empty review diff.'
else
    status=$?
    [[ $status == 1 ]] || exit "$status"
fi
printf 'Review:'
command_line git --literal-pathspecs diff "${revisions[@]}" -- "$@"
printf 'Commits:\n'
git --literal-pathspecs log "$base..$head" --oneline -- "$@"
if [[ $mode == staged && $base == "$head" ]]; then
    for action in ready verify; do
        command_line bash "$0" "$action" "$base" "$target" ${1:+--} "$@"
    done
fi
printf 'Whitespace (Standards):\n'
git --literal-pathspecs -c core.whitespace=cr-at-eol diff --check "${revisions[@]}" -- "$@"
