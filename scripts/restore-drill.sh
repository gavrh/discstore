#!/usr/bin/env bash
# Restore drill: drop the SQLite catalog, rebuild it from the blob store and
# verify every object's whole-file hash.
set -euo pipefail

usage() {
    cat <<'EOF'
usage: scripts/restore-drill.sh --offline [-n FILES] [-b BIN] [-f FAKE]
       scripts/restore-drill.sh --config FILE --live [--seed N] [-b BIN]

Offline (safe, loopback only): starts the bundled fake Discord server, creates
a temporary discord-backend store against it, uploads FILES random objects
(default 8), deletes the catalog, runs `rebuild` and verifies every object
byte-for-byte against its recorded BLAKE2b-256 hash.

Live (opt-in, talks to Discord): uses an existing discord-backend config.
Requires DISCORD_TOKEN and DISCSTORE_MASTER_KEY in the environment.
  1. records id and whole_hash of every object (`ls` + `stat`)
  2. optionally uploads N new random objects first (--seed N)
  3. moves catalog.sqlite (and -wal/-shm) aside to
     <catalog>.pre-drill-<timestamp>; nothing is deleted
  4. runs `rebuild` and downloads every recorded object, comparing hashes
On failure the moved-aside catalog is left in place for manual recovery.
Downloads every object once, so expect Discord API and bandwidth use.

  -b BIN   discstore binary (default: $DISCSTORE_BIN or
           _build/default/bin/discstore.exe)
  -f FAKE  fake Discord server for --offline (default: $DISCSTORE_FAKE_DISCORD
           or _build/default/discord/test/fake_discord_server.exe)
EOF
}

script_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
bin=${DISCSTORE_BIN:-$script_dir/../_build/default/bin/discstore.exe}
fake=${DISCSTORE_FAKE_DISCORD:-$script_dir/../_build/default/discord/test/fake_discord_server.exe}
mode=""
config=""
files=8
seed=0

while (( $# )); do
    case $1 in
        --offline) mode=offline ;;
        --live) mode=live ;;
        --config) config=${2:?--config needs a value}; shift ;;
        --seed) seed=${2:?--seed needs a value}; shift ;;
        -n) files=${2:?-n needs a value}; shift ;;
        -b) bin=${2:?-b needs a value}; shift ;;
        -f) fake=${2:?-f needs a value}; shift ;;
        -h|--help) usage; exit 0 ;;
        *) usage >&2; exit 2 ;;
    esac
    shift
done

[[ -n $mode ]] || { usage; exit 2; }
[[ -x $bin ]] || { echo "error: discstore binary not found: $bin" >&2; exit 2; }
[[ $files =~ ^[0-9]+$ && $seed =~ ^[0-9]+$ ]] || {
    echo "error: counts must be non-negative integers" >&2; exit 2; }

work=$(mktemp -d "${TMPDIR:-/tmp}/discstore-drill.XXXXXX")
fake_pid=""
cleanup() {
    local status=$?
    if (( status != 0 )) && [[ -s $work/stderr.log ]]; then
        echo "last discstore stderr:" >&2
        tail -n 5 "$work/stderr.log" >&2
    fi
    [[ -z $fake_pid ]] || kill "$fake_pid" 2>/dev/null || true
    rm -rf -- "$work"
}
trap cleanup EXIT

die() { echo "FAIL: $*" >&2; exit 1; }
ds() { "$bin" --config "$config" "$@" 2>>"$work/stderr.log"; }
hash_of() { b2sum -l 256 "$1" | cut -d' ' -f1; }

seed_objects() {
    local count=$1 k src
    for ((k = 1; k <= count; k++)); do
        src=$work/seed-$k.bin
        head -c $((RANDOM * (RANDOM % 16 + 1) + 1)) /dev/urandom >"$src"
        ds put "$src" --name "drill-$k.bin" >/dev/null
        rm -f -- "$src"
    done
}

if [[ $mode == offline ]]; then
    if [[ -z ${DISCSTORE_MASTER_KEY:-} ]]; then
        DISCSTORE_MASTER_KEY=$(od -An -tx1 -N32 /dev/urandom | tr -d ' \n')
    fi
    export DISCSTORE_MASTER_KEY
    export DISCORD_TOKEN=offline-drill-token
    [[ -x $fake ]] || die "fake Discord server not found: $fake (run dune build)"
    "$fake" >"$work/fake.out" 2>"$work/fake.err" &
    fake_pid=$!
    endpoint=""
    for _ in $(seq 50); do
        endpoint=$(head -n1 "$work/fake.out" 2>/dev/null || true)
        [[ -n $endpoint ]] && break
        sleep 0.1
    done
    [[ -n $endpoint ]] || die "fake Discord server did not start"
    config=$work/config.json
    cat >"$config" <<JSON
{"data_dir": "$work/data", "backend": "discord", "discord_endpoint": "$endpoint",
 "discord_channels": ["drill-channel"], "discord_guild_id": "drill-guild",
 "discord_timeout": 10}
JSON
ds volume add vol-drill --guild drill-guild --channel drill-channel >/dev/null
seed_objects "$files"
catalog=$work/data/catalog.sqlite
else
    [[ -n $config ]] || die "--live needs --config FILE"
    [[ -n ${DISCORD_TOKEN:-} ]] || die "DISCORD_TOKEN is required for --live"
    [[ -n ${DISCSTORE_MASTER_KEY:-} ]] || die "DISCSTORE_MASTER_KEY is required"
    (( seed == 0 )) || seed_objects "$seed"
    json_field() {
        tr -d '\n' <"$config" | sed -n "s/.*\"$1\" *: *\"\([^\"]*\)\".*/\1/p"
    }
catalog=$(json_field catalog_path)
if [[ -z $catalog ]]; then
    data_dir=$(json_field data_dir)
    [[ -n $data_dir ]] || die "cannot find data_dir in $config"
    catalog=$data_dir/catalog.sqlite
fi
fi

# id <tab> whole_hash for every object.
ds ls | cut -f1 | while read -r id; do
[[ -n $id ]] || continue
hash=$(ds stat "$id" | sed -n 's/.*"whole_hash": *"\([0-9a-f]*\)".*/\1/p' | head -n1)
printf '%s\t%s\n' "$id" "$hash"
done >"$work/expected.tsv"

total=$(wc -l <"$work/expected.tsv")
(( total > 0 )) || die "no objects to verify"
echo "recorded $total objects"

if [[ $mode == offline ]]; then
    rm -f -- "$catalog" "$catalog-wal" "$catalog-shm"
else
    backup=$catalog.pre-drill-$(date +%Y%m%d%H%M%S)
    for suffix in "" -wal -shm; do
        [[ -e $catalog$suffix ]] && mv -- "$catalog$suffix" "$backup$suffix"
    done
    echo "catalog moved to $backup"
fi

ds rebuild || die "rebuild reported errors"

verified=0
while IFS=$'\t' read -r id expected; do
    ds get "$id" "$work/object" || die "$id: get failed after rebuild"
    got=$(hash_of "$work/object")
    [[ $got == "$expected" ]] || die "$id: hash mismatch after rebuild"
    rm -f -- "$work/object"
    verified=$((verified + 1))
done <"$work/expected.tsv"

ds fsck >/dev/null || die "fsck reported errors after rebuild"
echo "restore drill passed: $verified/$total objects verified"
