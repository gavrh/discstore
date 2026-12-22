#!/usr/bin/env bash
# Offline soak test against the local backend in a temporary directory.
set -euo pipefail

usage() {
    cat <<'EOF'
usage: scripts/soak.sh [-n ITERATIONS] [-k] [-b DISCSTORE_BIN]

Runs repeated put/get/ls/rm/scrub/gc/thumbs/maintain cycles against the local
backend in a fresh temporary directory, checking every download byte-for-byte
and running fsck at the end. Never touches Discord or any existing data.

  -n ITERATIONS  number of cycles (default 20)
  -k             keep the temporary directory for inspection
  -b BIN         discstore binary (default: $DISCSTORE_BIN or
                 _build/default/bin/discstore.exe; run `dune build` first)

DISCSTORE_MASTER_KEY is used if set, otherwise a random key is generated for
the run. Exits non-zero on the first integrity failure.
EOF
}

iterations=20
keep=0
script_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
bin=${DISCSTORE_BIN:-$script_dir/../_build/default/bin/discstore.exe}

while getopts ":n:kb:h" opt; do
    case $opt in
        n) iterations=$OPTARG ;;
        k) keep=1 ;;
        b) bin=$OPTARG ;;
        h) usage; exit 0 ;;
        *) usage >&2; exit 2 ;;
    esac
done

if ! [[ $iterations =~ ^[1-9][0-9]*$ ]]; then
    echo "error: -n must be a positive integer" >&2
    exit 2
fi
if [[ ! -x $bin ]]; then
    echo "error: discstore binary not found: $bin (run dune build)" >&2
    exit 2
fi

work=$(mktemp -d "${TMPDIR:-/tmp}/discstore-soak.XXXXXX")
cleanup() {
    local status=$?
    if (( status != 0 )) && [[ -s $work/stderr.log ]]; then
        echo "last discstore stderr:" >&2
        tail -n 5 "$work/stderr.log" >&2
    fi
    if (( keep )); then
        echo "kept $work"
    else
        rm -rf -- "$work"
    fi
}
trap cleanup EXIT

if [[ -z ${DISCSTORE_MASTER_KEY:-} ]]; then
    DISCSTORE_MASTER_KEY=$(od -An -tx1 -N32 /dev/urandom | tr -d ' \n')
fi
export DISCSTORE_MASTER_KEY

config=$work/config.json
printf '{"data_dir": "%s", "backend": "local"}\n' "$work/data" >"$config"
mkdir -p "$work/src" "$work/out"

ds() { "$bin" --config "$config" "$@" 2>>"$work/stderr.log"; }
die() { echo "FAIL: $*" >&2; exit 1; }

ds volume add vol-soak --guild soak-guild >/dev/null

declare -A expected=()

make_file() {
    local path=$1 size=$2
    case $((RANDOM % 3)) in
        0) head -c "$size" /dev/urandom >"$path" ;;
        1) head -c "$size" < <(yes "soak-$RANDOM") >"$path" ;;
        2) : >"$path" ;;
    esac
}

for ((i = 1; i <= iterations; i++)); do
    for j in 1 2 3; do
        src=$work/src/$i-$j.bin
        make_file "$src" $((RANDOM * (RANDOM % 64 + 1)))
        id=$(ds put "$src" --name "soak-$i-$j.bin")
        expected[$id]=$(sha256sum <"$src" | cut -d' ' -f1)
        rm -f -- "$src"
    done

    listing=$(ds ls)
    for id in "${!expected[@]}"; do
        grep -q "^$id"$'\t' <<<"$listing" || die "iteration $i: $id missing from ls"
        ds get "$id" "$work/out/$id"
        got=$(sha256sum <"$work/out/$id" | cut -d' ' -f1)
        [[ $got == "${expected[$id]}" ]] || die "iteration $i: $id content mismatch"
        rm -f -- "$work/out/$id"
    done

    ids=("${!expected[@]}")
    if (( ${#ids[@]} > 4 )); then
        victim=${ids[RANDOM % ${#ids[@]}]}
            ds rm "$victim" >/dev/null
            unset "expected[$victim]"
    fi

    if (( i % 5 == 0 )); then
        ds scrub --checksum >/dev/null || die "iteration $i: scrub failed"
        ds gc --grace 0 >/dev/null
        ds thumbs >/dev/null || die "iteration $i: thumbs failed"
        ds maintain --all >/dev/null || die "iteration $i: maintain failed"
    fi
    echo "iteration $i/$iterations: ${#expected[@]} objects"
    done

    ds gc --grace 0 >/dev/null
    ds fsck >/dev/null || die "fsck reported errors"
    for id in "${!expected[@]}"; do
        ds get "$id" "$work/out/$id"
        got=$(sha256sum <"$work/out/$id" | cut -d' ' -f1)
        [[ $got == "${expected[$id]}" ]] || die "final: $id content mismatch"
        rm -f -- "$work/out/$id"
    done
    ds usage
    echo "soak passed: $iterations iterations, ${#expected[@]} objects verified"
