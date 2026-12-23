# discstore

An OCaml service that stores arbitrary files as encrypted, deduplicated, chunked Discord message attachments. A local node keeps only a catalog (SQLite) and temporary or cache files; the object bytes live in Discord. Discord is treated as lossy, rate-limited storage, so the catalog is reconstructible from what Discord still holds and every byte served is verified before it reaches the client

> [!IMPORTANT]
> This project is an experimental proof of concept, not a supported or production-ready storage system. It is not affiliated with, endorsed by, or supported by Discord. It is unclear whether using Discord as a general-purpose file store complies with Discord's Terms of Service, Developer Terms, or Developer Policy, and sustained or heavy use may be considered abuse or excessive usage. Discord may delete content or suspend or terminate accounts or applications at any time, with no guarantee your data remains available. **Use at your own risk.**

The project is split into:

- `lib/`: the engine library (`discstore`): chunking, compression, encryption, catalog, packs, manifests, replication, scrub/repair/rebuild/GC, metrics and logging
- `discord/`: the Discord blob backend (`discstore_discord`), built on the REST-only `discordml` library (`discord` package), including URL caching, rate limiting, uploads, downloads and quarantine
- `web/`: the HTTP API, sessions, web UI and `discstore_web` server (`discstore_web`)
- `bin/`: the operator CLI (`discstore`)

Features:

- Content-defined chunking with global deduplication across accounts (chunk identity is the BLAKE2b-256 of plaintext)
- Per-object AES-256-GCM encryption with keys wrapped by a master key held only in the environment
- Per-chunk codec selection: `zstd` (level 3 by default) or `stored` for already-compressed data
- Small-file packing (up to 64 objects or 4 MiB per pack) with per-object zstd frames
- A local-filesystem backend for offline development and tests, and a Discord backend for real storage
- Multi-user API with local accounts, admin role, revocable API keys and session cookies
- Resumable upload sessions, range streaming through the server, and derived WebP thumbnails
- Catalog rebuild from Discord manifests and bulk message pagination, replication (RF=2, off by default), scrub, repair, orphan GC and quarantine
- Prometheus-text `/metrics` and structured JSON logs
- A minimal server-rendered web UI with no frontend framework or build step

Licensed under the [MIT License](/LICENSE)

## Contents

- [Quickstart](#quickstart)
- [Configuration reference](#configuration-reference)
- [CLI reference](#cli-reference)
- [HTTP API](#http-api)
- [Web UI](#web-ui)
- [Scripts](#scripts)
- [Architecture](#architecture)
- [Limits and caveats](#limits-and-caveats)

## Quickstart

### Build

Requirements: OCaml and dune (`dune-project` uses `(lang dune 3.24)` and generates the `.opam` files), plus the system libraries for SQLite and zstd (`libsqlite3`, `libzstd`, and zlib/GMP for Cryptokit as required by your package manager)

The repository defines three opam packages:

- `discstore`: the core engine library (no Discord dependency)
- `discstore-discord`: the Discord backend library, adding `discordml` (`discord` package), `eio`, `cohttp-eio`, `http`, `uri`, `tls`, `tls-eio`, `ca-certs` and `domain-name`
- `discstore-web`: the web library plus both executables, `discstore` and `discstore_web`

The `discord` package used by `discord/` is [discordml](https://github.com/gavrh/discordml) and is not on the opam repository, so pin it from its repository before installing dependencies:

```sh
opam pin add discord git+https://github.com/gavrh/discordml.git
opam install . --deps-only
dune build
```

`dune build` produces `_build/default/bin/discstore.exe` and `_build/default/web/bin/discstore_web.exe`; the public install names are `discstore` and `discstore_web`. Install them with `opam install .`, or into a prefix with `dune install --prefix <prefix>`. The examples below use `discstore` and `discstore_web` from `PATH`; from the build tree you can equivalently use `dune exec discstore -- ...` and `dune exec discstore_web -- ...`

### Minimal local setup

Create a JSON config file, for example `discstore.json`:

```json
{
  "data_dir": "/var/lib/discstore",
  "backend": "local"
}
```

Secrets come only from environment variables. The master key must be exactly 64 hex characters (32 bytes):

```sh
export DISCSTORE_MASTER_KEY="<64 hex characters>"
export DISCSTORE_CONFIG=/path/to/discstore.json   # optional; default discstore.json
```

The CLI and server accept `--config FILE` (or `--config=FILE`) instead of relying on `DISCSTORE_CONFIG`

Add a volume (at least one healthy volume is required before storing objects), upload and fetch:

```sh
DISCSTORE_MASTER_KEY="$DISCSTORE_MASTER_KEY" \
  discstore --config discstore.json \
  volume add vol-local

discstore --config discstore.json \
  put ./hello.txt --name hello.txt
# prints the object id

discstore --config discstore.json ls
discstore --config discstore.json get <object-id> ./hello.out
```

With `backend: "local"`, blobs are written under `blob_dir` (default `<data_dir>/blobs`) and the catalog to `catalog_path` (default `<data_dir>/catalog.sqlite`). No Discord token is needed

### Run the web server

Create the first admin either from the CLI or with `bootstrap_admin`:

```sh
export DISCSTORE_ADMIN_PASSWORD='choose-a-password'
discstore_web --config discstore.json admin create admin
discstore_web --config discstore.json serve
```

`admin create <username>` prints the new user id and reads the password from `DISCSTORE_ADMIN_PASSWORD`. Alternatively, set `"bootstrap_admin": "admin"` in the config; when the web server starts it creates that admin if it does not already exist, again using `DISCSTORE_ADMIN_PASSWORD`

The server listens on `127.0.0.1:8080` by default. Open `http://127.0.0.1:8080/login` to log in, or use the HTTP API

### Switch to the Discord backend

Set `"backend": "discord"` in the config and provide a Discord bot token in `DISCORD_TOKEN`:

```json
{
  "data_dir": "/var/lib/discstore",
  "backend": "discord",
  "discord_guild_id": "123456789012345678",
  "discord_channels": ["123456789012345679"]
}
```

```sh
export DISCORD_TOKEN='<bot token>'
export DISCSTORE_MASTER_KEY='<64 hex characters>'

discstore --config discstore.json \
  volume add vol-main --guild 123456789012345678 --channel 123456789012345679
```

The primary channel comes from the volume created with `volume add --channel`; the first healthy volume in the catalog is selected for writes. `discord_guild_id` and `discord_channels` are recorded/used as defaults for replication and rebuild, not as a replacement for the volume's channel

Useful next steps on Discord:

- Add another volume with a different channel to spread writes
- Enable replication with `"replication_enabled": true` and either `replica_channel_id` or a second entry in `discord_channels`
- Run `rebuild` after losing the catalog; it scans the configured channels, volume channels and replica channels
- Use `scripts/restore-drill.sh` to rehearse catalog recovery (see [Scripts](#scripts))

## Configuration reference

Configuration is JSON read by `lib/config.ml`. Secrets are not read from JSON: `master_key` comes only from `DISCSTORE_MASTER_KEY`, the Discord token only from `DISCORD_TOKEN`, and admin passwords only from `DISCSTORE_ADMIN_PASSWORD`

Fields in `Config.t` (JSON key names unless noted):

| Field / JSON key | Type | Default | Meaning |
| --- | --- | --- | --- |
| `data_dir` | string | required | Base directory for the catalog, blobs, uploads and maintenance state |
| `catalog_path` | string | `<data_dir>/catalog.sqlite` | SQLite catalog path |
| `blob_dir` | string | `<data_dir>/blobs` | Local blob-store directory (used by the `local` backend; upload temp files go under `<data_dir>/uploads`) |
| `max_file_bytes` (field `default_max_file_bytes`) | int | `20971520` (20 MiB) | Default maximum object/chunk sizing basis for new volumes. If `max_file_bytes` is absent, the legacy key `default_max_file_bytes` is also accepted |
| `zstd_level` | int | `3` | zstd compression level used when the codec is `zstd` |
| `pack_enabled` | bool | `true` | Enable small-file packing of chunks into pack blobs |
| `pack_max_objects` | int | `64` | Maximum chunks in one pack |
| `pack_max_bytes` | int | `4194304` (4 MiB) | Maximum total frame bytes in one pack |
| `pack_max_object_bytes` | int | `1048576` (1 MiB) | Chunks whose plaintext exceeds this are stored standalone rather than packed |
| `gc_grace_seconds` | float | `3600.0` | Grace period before unreferenced intents/files/messages are collected |
| `master_key` | string | env `DISCSTORE_MASTER_KEY` (required) | 64 hex characters (32 bytes); no JSON key |
| `backend` | string | `"local"` | `"local"` or `"discord"` |
| `discord_batch_size` | int | `10` | Maximum attachments per Discord message for batch uploads, 1-10 |
| `discord_url_refresh_margin` | float | `300.0` | Refresh signed attachment URLs this many seconds before expiry; must be non-negative |
| `discord_timeout` | float | `30.0` | HTTP timeout in seconds for Discord and CDN requests; must be positive |
| `discord_endpoint` | string option | `null` | Override Discord REST endpoint (used by the fake server and tests) |
| `discord_channels` | string list | `[]` | Extra channel IDs: fallback replica channels when `replica_channel_id` is unset, and channels included in `rebuild` |
| `discord_guild_id` | string | `""` | Fallback replica guild when `replica_guild_id` is unset; also used when rebuilding a volume discovered only from a channel |
| `listen_address` | string | `"127.0.0.1"` | Web server bind address (`localhost` or an IP address) |
| `listen_port` | int | `8080` | Web server TCP port |
| `session_ttl_seconds` | float | `604800.0` (7 days) | Session and upload-session lifetime in seconds |
| `cookie_secure` | bool | `false` | Add the `Secure` attribute to the session cookie |
| `bootstrap_admin` | string option | `null` | Username for an admin created on web server startup if absent, using `DISCSTORE_ADMIN_PASSWORD` |
| `thumbnails_enabled` | bool | `true` | Enable thumbnail generation and serving |
| `thumbnail_max_source_bytes` | int | `67108864` (64 MiB) | Maximum source image/video size for thumbnails; must be non-negative |
| `maintenance_scrub_interval` | float | `0.0` | Seconds between scheduled scrubs; `0` disables |
| `maintenance_scrub_checksum` | bool | `false` | Read and checksum chunk data during scheduled scrubs (instead of existence/remote checks) |
| `maintenance_repair` | bool | `false` | Automatically run repair after a scheduled scrub reports failures |
| `maintenance_gc_interval` | float | `0.0` | Seconds between scheduled GC runs; `0` disables |
| `maintenance_thumbs_interval` | float | `0.0` | Seconds between scheduled thumbnail runs; `0` disables |
| `maintenance_thumbs_limit` | int | `100` | Maximum objects per thumbnail run; `0` means no limit |
| `replication_enabled` | bool | `false` | Enable RF=2 replication (Discord backend only). Requires `replica_channel_id` or non-empty `discord_channels` |
| `replica_channel_id` | string option | `null` | Replica channel; defaults to the first usable entry in `discord_channels` |
| `replica_guild_id` | string option | `null` | Replica guild; defaults to `discord_guild_id` |

Notes:

- `DISCSTORE_CONFIG` selects the config path when `--config` is not given; otherwise `discstore.json` is used
- `discord_channels` and `discord_guild_id` provide defaults for replication and rebuild; the active write channel is the channel of the selected volume
- `replication_enabled` is rejected on startup with the `local` backend and requires a distinct replica channel for replicas to be written
- Type errors, negative intervals and out-of-range values fail config loading with a message naming the field

## CLI reference

`discstore [--config FILE] <command>` (also `--config=FILE`). Without `--config`, it reads `DISCSTORE_CONFIG`, then `discstore.json`. Commands operate on the configured backend; errors exit non-zero (usage errors exit 2)

| Command | Description / options |
| --- | --- |
| `put <path> [--name NAME]` | Upload a local file; prints the new object id. Default name is the file basename |
| `get <object-id> [output-path]` | Download and decrypt/verify an object. Without `output-path`, writes bytes to stdout |
| `ls` | List objects as tab-separated `id`, `name`, `size`, `codec_summary` |
| `stat <object-id>` | Print pretty JSON with the object metadata, ordered chunks and each chunk's locations |
| `rm <object-id>` | Delete an object from the catalog (prints the id); blobs are reclaimed by `gc` |
| `quarantine clear [--name NAME]` | Clear quarantined blob name(s) and print the cleared count. On the local backend this is a no-op returning 0 |
| `volume add [volume-id] [--guild ID] [--channel ID] [--max-file-bytes N]` | Add a volume (id auto-generated as `vol-<hex>` if omitted) and print its id |
| `volume ls` (or `volume`) | Print volumes as `volume`, `guild`, `channel`, `max_file_bytes`, `used_bytes`, `health` |
| `usage` | Print informational usage per volume and guild, plus total |
| `fsck` | Validate catalog/blob invariants and read every object; prints counts or errors and exits 1 on failure |
| `scrub [--checksum]` | Verify present locations; with `--checksum` read, decrypt and hash each chunk. On the local backend checksums are enabled by default; on Discord they are off unless requested. Exits 1 on failures |
| `repair` | Scrub, then re-upload each missing location from another valid present location; exits 1 if any are unrecoverable |
| `rebuild [--channel ID]...` | Rebuild the catalog from Discord attachments/manifests. Discord backend only; `--channel` is repeatable and added to configured/volume/replica channels |
| `gc [--grace SECONDS] [--now UNIX_TIME]` | Collect unreferenced chunks, locations, packs, intents and blobs; also removes Discord messages whose attachments are all unreferenced and older than the grace period. `--now` overrides the clock |
| `thumbs [--limit N]` | Generate missing thumbnails, optionally limiting the number of objects (`--limit` must be positive) |
| `maintain [--all \| --task scrub\|gc\|thumbs]...` | Run maintenance tasks that are due, or `--all` / the named `--task`s. Exits 1 if another run holds the lock or a task fails |

Examples:

```sh
discstore --config discstore.json put ./photo.jpg --name photo.jpg
discstore --config discstore.json stat <object-id>
discstore --config discstore.json scrub --checksum
discstore --config discstore.json rebuild --channel 123456789012345679
discstore --config discstore.json gc --grace 3600
discstore --config discstore.json maintain --task scrub --task gc
```

`discstore_web` usage:

```text
discstore_web [--config FILE] [serve | admin create <username>]
```

- No command or `serve` starts the HTTP server and scheduled maintenance loop
- `admin create <username>` creates an admin account using `DISCSTORE_ADMIN_PASSWORD` and prints the user id. It fails if the username exists

## HTTP API

Paths are unversioned. JSON requests and responses use `application/json`; errors are `{"error": "..."}` (except UI pages). Authentication accepts either an `Authorization: Bearer <token>` header (checked first) or the `discstore_session` cookie. Tokens are session tokens (`dss_...`, returned by login) or API keys (`dsk_...`, created by an admin). Only BLAKE2b-256 hashes of tokens are stored in the catalog. The session cookie is `discstore_session` with `HttpOnly`, `SameSite=Lax`, `Path=/`, `Max-Age`, and optionally `Secure` when `cookie_secure` is true

### Routes

| Method and path | Auth | Notes |
| --- | --- | --- |
| `GET /status` | none | `200 {"status":"ok"}` |
| `GET /metrics` | admin | Prometheus text format (`text/plain; version=0.0.4`) |
| `POST /login` | none | JSON `{username, password}` returns `{token, user, expires_at}` and sets the session cookie. With `application/x-www-form-urlencoded` it handles the login form and redirects (`303`) to `/` or returns the HTML login page with `401` |
| `POST /logout` | optional | Deletes the session if a token is supplied and clears the cookie; `204` for JSON, `303` to `/login` for form posts |
| `POST /objects`, `PUT /objects` | user | Upload an object. Body is either raw bytes or `multipart/form-data` with a file part. Name comes from multipart `name`/filename, else query `?name=`, `X-Object-Name`, or `Content-Disposition` filename. Returns `201` with object metadata. Body limit is the largest volume `max_file_bytes` plus 64 KiB multipart overhead (`413` when exceeded) |
| `GET /objects` | user | List catalog metadata only. Query `limit` (default 50, clamped 1-1000), `offset` (default 0). Admins may filter with `owner`; other users always see only their own objects. Returns `{objects, limit, offset, total}` |
| `GET /objects/{id}` | owner/admin | Object metadata plus ordered `chunks` (id, plaintext_size, stored_size, codec, flags, container_version). No byte fetch |
| `DELETE /objects/{id}` | owner/admin | Remove from catalog; returns `204` |
| `GET /objects/{id}/content`, `HEAD /objects/{id}/content` | owner/admin | Stream object bytes through the server. Supports a single `Range: bytes=...` (returns `206` with `Content-Range`; `416` when unsatisfiable). Default is `application/octet-stream` with `Content-Disposition: attachment`; `?inline=1` (also `true`/`yes`) uses the media content type, `inline` disposition and a restrictive CSP. Includes `Accept-Ranges: bytes` and `X-Content-Type-Options: nosniff` |
| `GET /objects/{id}/thumb`, `HEAD /objects/{id}/thumb` | owner/admin | Returns the WebP preview (`image/webp`), or `404` if no preview exists |
| `POST /upload-sessions` | user | JSON `{name}` creates a resumable upload session and returns `201` with `id` (`ups-...`), `owner`, `name`, `acknowledged_offset`, `chunk_plan` (`"[]"`), `expires_at`, `created_at` |
| `GET /upload-sessions/{id}` | owner/admin | Session status; expired sessions are deleted and return `404` |
| `PUT /upload-sessions/{id}`, `PATCH /upload-sessions/{id}` | owner/admin | Append a body chunk at the acknowledged offset. Offset comes from `?offset=`, `Content-Range: bytes N-...`, or `X-Upload-Offset`. A mismatch returns `409` with `acknowledged_offset`. Success returns `{id, name, acknowledged_offset, expires_at}` |
| `POST /upload-sessions/{id}/complete` | owner/admin | Assemble the temporary upload file, store the object, delete the session and return `201` object metadata |
| `DELETE /upload-sessions/{id}` | owner/admin | Discard the temporary file and session; `204` |
| `GET /admin/users` | admin | `{users: [{id, username, role, created_at}]}` |
| `POST /admin/users` | admin | JSON `{username, password, role?}`; role is `user` (default) or `admin`. Returns `201` user metadata; `409` if the username exists |
| `DELETE /admin/users/{id}` | admin | Delete a user; `204` |
| `GET /admin/keys` | admin | `{keys: [{id, label, user_id, revoked, created_at, revoked_at}]}` |
| `POST /admin/keys` | admin | JSON `{user_id, label?}` creates a key and returns `201` with the raw `key` (`dsk_...`) once, plus metadata |
| `POST /admin/keys/{id}/revoke` | admin | Revoke a key and return updated key metadata |
| `GET /admin/usage` | admin | `{volumes, guilds, total_used_bytes}` informational usage totals |

Object JSON fields: `id`, `owner`, `name`, `size`, `whole_hash`, `codec_summary`, `preview_ref` (chunk id or `null`), `state`, `created_at`

UI routes (`GET /`, `GET /login`, `POST /login`, `POST /logout`, `GET /style.css`, `POST /upload`, `POST /{id}/delete`, `GET /{id}`, `GET /{id}/content`, `GET /admin`) are handled by the HTML layer; see [Web UI](#web-ui). `{id}/content` also works through the UI path with `GET`/`HEAD` for inline viewers and downloads

### Example

```sh
# Login and keep the cookie
curl -i -c cookies.txt -H 'Content-Type: application/json' \
  -d '{"username":"admin","password":"choose-a-password"}' \
  http://127.0.0.1:8080/login

# Upload with a bearer token or session cookie
curl -b cookies.txt -X PUT \
  -H 'X-Object-Name: notes.txt' \
  --data-binary @notes.txt \
  http://127.0.0.1:8080/objects

curl -b cookies.txt http://127.0.0.1:8080/objects
curl -b cookies.txt -H 'Range: bytes=0-99' \
  http://127.0.0.1:8080/objects/<object-id>/content
```

## Web UI

The bundled UI is server-rendered HTML with one static stylesheet (`/style.css`); there is no frontend framework, bundler or build step, and the only script is an inline confirmation prompt on delete

- **Login/logout**: form at `/login` sets or clears the `discstore_session` cookie. Unauthenticated pages redirect to `/login`
- **Catalog list** (`/`): paginated metadata table (`limit`/`offset`, defaults 50/1), with type labels derived from the filename extension, creation time, size, and a 48px thumbnail when `preview_ref` exists. Admins see all objects; other users see their own. Includes an upload form and, for admins, a link to `/admin`
- **Object page** (`/{id}`): metadata and a download link. Images render with `<img>`, video and audio with native controls (using `?inline=1`), text files show the first 64 KiB escaped in `<pre>`, and other types show a download link. A delete form posts to `/{id}/delete`
- **Upload** (`POST /upload`): multipart form; stores the object, assigns ownership and redirects to the object page. Oversized files return `413`
- **Admin** (`/admin`): usage and volume health/guild totals view. Only the built-in admin role can open it; JSON admin operations stay on the API routes above

Object bytes never load during page rendering except the explicit text preview and thumbnail; lists and metadata are catalog-only

## Scripts

Both scripts are executable Bash scripts under `scripts/`. They use the built CLI binary by default (`$DISCSTORE_BIN` or `_build/default/bin/discstore.exe`) and are also wired into dune's `runtest` alias

### `scripts/soak.sh`

```text
scripts/soak.sh [-n ITERATIONS] [-k] [-b DISCSTORE_BIN]
```

- `-n ITERATIONS`: cycles (default 20, positive integer)
- `-k`: keep the temporary directory for inspection
- `-b BIN`: CLI binary path (default `$DISCSTORE_BIN` or `_build/default/bin/discstore.exe`)
- `-h`: print usage (the script uses Bash `getopts`, so `-h` is the help flag; `--help` is not parsed)

It runs entirely offline against the `local` backend in a fresh temporary directory and never touches Discord or existing data. It creates a random master key if `DISCSTORE_MASTER_KEY` is unset, adds `vol-soak`, then each iteration writes three files (random, repeated-text, or empty), uploads them with `put --name`, checks `ls`, downloads and compares SHA-256 hashes, may delete one object when more than four exist, and every fifth iteration runs `scrub --checksum`, `gc --grace 0`, `thumbs`, and `maintain --all`. At the end it runs `gc --grace 0`, `fsck`, verifies all remaining objects, and prints `usage`. It exits non-zero on the first failure and prints the last stderr lines; `-k` keeps the work directory

### `scripts/restore-drill.sh`

```text
scripts/restore-drill.sh --offline [-n FILES] [-b BIN] [-f FAKE]
scripts/restore-drill.sh --config FILE --live [--seed N] [-b BIN]
```

- `--offline`: safe loopback mode using the bundled fake Discord server binary (default `$DISCSTORE_FAKE_DISCORD` or `_build/default/discord/test/fake_discord_server.exe`, overridden by `-f`). It generates a random master key if needed, starts the fake server, creates a temporary Discord-backend config pointing at its endpoint, adds `vol-drill`, uploads `FILES` random objects (`-n`, default 8), records each object's id and `whole_hash`, deletes the SQLite catalog (and `-wal`/`-shm`), runs `rebuild`, downloads every object and compares bytes against the recorded BLAKE2b-256, then runs `fsck`
- `--live`: opt-in mode against Discord using an existing Discord-backend config file (`--config FILE`) and the real `DISCORD_TOKEN` and `DISCSTORE_MASTER_KEY` environment variables. Optionally uploads `--seed N` new random objects first. It records id and `whole_hash` of every object via `ls` and `stat`, moves `catalog.sqlite` (and `-wal`/`-shm`) aside to `<catalog>.pre-drill-<timestamp>` (nothing is deleted), runs `rebuild`, downloads every object once and verifies its hash, then runs `fsck`. Downloads use Discord API and bandwidth. On failure the moved-aside catalog is left in place for manual recovery
- `-b BIN`: CLI binary path; `-f FAKE`: fake server binary; `-h`/`--help`: print usage

In both modes the script fails if there are no objects to verify, `rebuild` reports errors, any download hash mismatches, or `fsck` fails

## Architecture

### Objects, chunks and locations

An object is a named file with a catalog row (`id`, owner, name, size, whole hash, codec summary, optional `preview_ref`, state, wrapped key, created time). It is split into an ordered list of chunks. A chunk's identity is the BLAKE2b-256 hash of its plaintext, so identical plaintext chunks deduplicate globally across all objects and accounts. `chunk_refs` records `(chunk_id, object_id, ordinal)` for every object reference

Chunks are stored as blobs in a `Blob_store` implementation. Each physical copy is a location row: volume, channel, message id (populated by rebuild; the encoded Discord location string also carries it), attachment id/location string, replica index (`0` primary, `1` replica), state (`present` or `missing`), verification time, blob filename, optional pack id and frame offset/length. Replicas and locations are attributes of storage; they are never part of chunk identity

On the local backend, blobs are files under `blob_dir`, sharded by the first two characters of the filename. On the Discord backend, a location string encodes channel, message, attachment and attachment filename (`discord.v1:...` with percent encoding) and bytes are fetched through Discord or its CDN

### Chunking and packing

Chunking is content-defined (FastCDC-style gear hash) in `lib/chunker.ml`. Parameters are derived from the volume's `max_file_bytes`:

- `min_size = max_file_bytes / 5` (default 4 MiB for 20 MiB),
- `target_size = max_file_bytes * 3 / 5` (default 12 MiB),
- `max_size = max_file_bytes * 4 / 5` (default 16 MiB)

Empty input produces no chunks; otherwise the scan finds boundaries only after `min_size` and cuts at `max_size`. Chunk sizes above the packing threshold `pack_max_object_bytes` (default 1 MiB), empty chunks, or chunks when `pack_enabled` is false are stored standalone as one `ds1-c-...blob` attachment. Smaller chunks are packed

Packing (`lib/pack.ml`, `lib/store.ml`):

- Each pack blob starts with an 8-byte magic `DSPK\x01\x00\x00\x00` and is a concatenation of independent, encrypted per-chunk frames
- A pack closes at `pack_max_objects` (default 64) members or `pack_max_bytes` (default 4 MiB) total frame bytes, whichever comes first
- Each new member rewrites the pack blob with the new frame appended (the previous blob is deleted on success), updating the pack row and all member locations; the pack filename encodes the pack id, member count/sequence, codec character and flags
- Locations record `(frame_offset, frame_length)` so a chunk is read without unpacking the rest of the pack

### Compression and codec selection

Each chunk chooses a codec at write time (`lib/codec.ml`):

- `stored` for empty data, data whose first bytes match known already-compressed magics (JPEG, PNG, GIF, RIFF, ZIP, gzip, ID3/MP3, FLAC, Ogg, Matroska/WebM, zstd, xz, bzip2, 7z, RAR), or data whose 64 KiB sample (first half plus middle half) does not shrink under zstd
- `zstd` at `zstd_level` (default 3) otherwise

The codec is recorded per chunk in the catalog, in one filename character (`s`/`z`/`m` for packs), and as one byte in the encrypted container header. The choice is therefore non-sticky: future changes to codec selection do not require re-uploading old chunks

### Encryption and container format

Compression happens before encryption. Each object gets a random 32-byte data key; the key is wrapped with the master key using AES-256-GCM (format `DSWK1:<nonce hex>:<ciphertext+tag hex>`, AAD `DSWK1`) and stored on the object and in each chunk's `key_ref`

Each chunk container is:

| Bytes | Field |
| --- | --- |
| 1 | format version (`1`) |
| 1 | codec (`0` = stored, `1` = zstd) |
| 1 | flags (bit 0 marks preview chunks) |
| 12 | random AES-GCM nonce |
| 8 | plaintext size, big-endian 64-bit |
| remaining | AES-256-GCM ciphertext of compressed bytes followed by 16-byte tag |

The 23-byte header is authenticated as AES-GCM additional data. Random nonces are safe because deduplication keys on plaintext hashes, not ciphertext. Decryption verifies the tag, decompresses, checks plaintext size, and re-hashes plaintext to confirm chunk identity. Whole-object reads additionally check the object size and `whole_hash`

### Blob naming

Blob attachments use `ds1-<kind>-<hash>-<sequence>-<codec>-<flags>.blob`, decoded and validated by `lib/naming.ml`:

- `kind`: `c` chunk, `p` pack, `m` manifest;
- `hash`: 64 hex characters (chunk or pack id, or manifest content hash);
- `sequence`: non-negative integer (chunk ordinal, pack member count, or 0 for manifests);
- `codec`: one character (`s`, `z`, `m` for mixed packs, `j` for JSON manifests);
- `flags`: non-negative integer

### Catalog tables and invariants

SQLite runs in WAL mode with `synchronous=NORMAL` and foreign keys enabled. Tables:

| Table | Purpose |
| --- | --- |
| `volumes` | id, guild, channel, `max_file_bytes`, informational `used_bytes`, health, created time |
| `objects` | object metadata, `preview_ref`, state, `wrapped_key`, timestamps |
| `chunks` | chunk id, plaintext/stored sizes, codec, nonce, `key_ref`, flags, container version |
| `chunk_refs` | `(chunk_id, object_id, ordinal)` references for dedup and ordered reconstruction |
| `locations` | physical copies per chunk, volume, replica index, state, blob name, pack offset/length |
| `packs`, `pack_members` | open/sealed pack blobs and ordered frame members |
| `manifests` | per-object manifest attachment location |
| `intents` | in-flight upload intent rows with blob names, used for orphan detection |
| `upload_sessions` | resumable HTTP upload state, acknowledged offset, expiry |
| `users`, `sessions`, `api_keys` | local accounts, password hashes, session and API-key token hashes |
| `discord_url_cache`, `discord_deleted_locations`, `discord_quarantine` | Discord adapter cache of signed URLs per message, pending message deletion markers, and quarantined blob names with reasons |

Invariants enforced by `fsck` and the design:

- `preview_ref` is never part of an object's ordered chunk list and `chunks_without_refs` excludes previews; a preview cannot leak into a byte stream. `Preview.generate` also rejects a preview whose hash equals an object chunk
- Chunk identity is the plaintext hash; locations and replicas do not affect identity
- `chunk_refs` has contiguous ordinals per object and sums to the object size; `locations` reference existing chunks and matching blob filenames; packs' member counts/byte totals match membership
- Thumbnails are not replicated and do not count toward durability

### Manifests and rebuild

On the Discord backend, every `put` writes a JSON manifest attachment for the object (`ds1-m-...-0-j-0.blob`) containing object metadata (id, owner, name, size, whole hash, codec summary, wrapped key, created time), the ordered chunk list with codec/flags/sizes/nonce/key reference, and each chunk's locations (volume, replica index, pack id/offset/length, blob name), plus the primary volume metadata. The manifest itself is not encrypted; object and chunk bytes are encrypted

`rebuild` reconstructs catalog rows from Discord without the local catalog by bulk-paginating messages in every channel (explicit `--channel`s, catalog volume channels, `discord_channels`, and replica channels), decoding `ds1-*.blob` filenames, fetching manifests, and selecting the newest copy for each chunk/pack/manifest (preferring the primary channel for replica index 0 and non-primary channels for replicas). It recreates objects, chunks, chunk references, locations, packs and pack members, fetching container headers when an older manifest lacks metadata. Objects whose chunks or manifests are missing are reported as errors rather than silently accepted

### Replication

Replication is off by default and requires the Discord backend. When enabled (RF=2), each standalone chunk and each pack rewrite is uploaded to the primary volume (replica index 0) and a replica channel (replica index 1, using `replica_channel_id` or the first usable `discord_channels` entry distinct from the primary channel). A replica volume row is created automatically for the replica channel. Replica locations record state `missing` if the upload fails, and repair can re-upload a missing location to that replica channel. Packs replicate the whole pack blob; thumbnails never replicate. `rebuild` maps manifest replica locations to the corresponding replica copy

### Durability: scrub, repair, GC and quarantine

- **Scrub** checks every chunk and each present location. With checksums it reads, decrypts and verifies the hash; without checksums it checks remote message/attachment presence (Discord) or local read (local). Failures mark the location `missing`; successes update `verified_at`
- **Repair** runs a scrub (checksum default true), then for each missing location finds another present location whose container decrypts and matches the chunk, copies that container to the same volume/replica (or local blob), and turns the damaged location into a standalone present location. If the damaged copy belonged to a pack, the pack membership is removed and the pack is cleaned up or recounted. Locations with no valid source are reported unrecoverable
- **GC** removes chunks with no `chunk_refs` and no `preview_ref`, their locations/chunks, affected pack members/packs, adjusts informational `used_bytes`, expires old intent rows after `gc_grace_seconds`, and deletes local blobs not referenced by any location, pack, manifest or intent. On Discord it also scans channels and bulk-deletes messages whose attachments are all unreferenced and whose timestamp is older than the grace cutoff
- **Quarantine** records blob names that Discord permanently rejected with specific attachment-related error codes (`50046`, `50110`, `50123`); other 4xx responses do not quarantine the name. While quarantined, uploads using that blob name fail with `quarantined <name>: <reason>`. `quarantine clear [--name NAME]` removes the block

### Discord backend behaviour

- **Volumes and channels.** Writes use the first healthy volume's channel via `Catalog.pick_volume` / `resolve_channel`; a missing volume or empty channel is an error. A volume can be given any channel id with `volume add --guild ... --channel ...`
- **Uploads and batching.** Attachment uploads use `Message.send_files` with empty content and a random nonce (24 hex characters). The backend supports batches of up to `discord_batch_size` attachments (default and maximum 10) per message via `put_batch`; a failing multi-attachment batch is split recursively (10 → 5 → 2 → 1); the store currently uploads each chunk, pack or manifest blob as a single-item upload. Batches are split on transient errors after retries and on 413. `locations_of_message` maps returned attachments back to blob names and caches their signed URLs
- **Rate limiting.** A scheduler enforces per-channel in-flight concurrency (default 2), global in-flight concurrency (default 20), and global request starts per second (default 40). Channel selection scores configured channels by read-only discordml snapshots (`wait_time`, rate-limit remaining) and local block times. 429 responses record `retry_after` (global or channel), sleep with jitter and retry up to `max_rate_attempts` (default 20)
- **Retries and errors.** Timeouts, network errors and 5xx retry with exponential backoff (base 0.1s, max 5s, jitter up to 0.1s) up to `max_attempts` (default 3). 401/403 fail fast, mark the backend and current volume `unhealthy`, and reject subsequent calls until restarted. 413 shrinks the volume's `max_file_bytes` (at most half, bounded below by 5 and above by old-1, or the offending size) and retries the chunk upload up to 8 shrinks; the new size is persisted to the volume row and used to re-chunk future objects. Other 4xx are returned without quarantining blob names unless one of the specific codes above applies
- **URL expiry and caching.** Resolved attachment URLs are cached per `(channel, message, attachment)` in memory and in the catalog with their expiry. A URL is refreshed when expiry is unknown or within `discord_url_refresh_margin` (default 300s) of now; a CDN 403/404 triggers one message re-fetch and retry. An API 404 on a message marks it deleted and returns `Message_deleted`. Deleted message copies are marked in `discord_deleted_locations` and purged with individual deletes or bulk delete (up to 100 messages per request). Content bytes are always proxied through the server; clients are never redirected to signed URLs
- **CDN fetch.** Downloads use a separate TLS/cohttp client with `discord_timeout`, following only HTTP status + body; non-200 or exhausted refresh attempts return a CDN error

### Range reads and streaming

Object content is served only by the server. `GET/HEAD /objects/{id}/content` parses a single `Range` header (`bytes=start-end`, open-ended, or suffix), returns `416` with `Content-Range: bytes */total` for unsatisfiable ranges, `206` with `Content-Range` and the slice length for satisfiable ranges, and `200` otherwise; multi-range requests are ignored and return the full object. The response body is streamed as a sequence of slices from `Backend.range_slices`, which walks only overlapping chunks in order, decrypting and verifying each chunk before slicing it. `HEAD` returns headers without a body. Inline viewers use `?inline=1`; downloads use attachment disposition and `application/octet-stream`

### Thumbnails

Thumbnails are separate derived chunks (not members of an object's chunk list) stored as standalone blobs with flag bit 1 set, never replicated, and referenced by `objects.preview_ref`. Generation uses external tools found on `PATH`: ImageMagick `magick` or `convert` for images and `ffmpeg` plus ImageMagick for one video frame (seeking 1s, falling back to 0). Encoding targets 320x320 best-fit (`320x320>`), strips metadata, quality 80, and output is verified as WebP. ImageMagick is run with memory/map limits and a 30s process timeout. Only images and videos are candidates; source size is limited by `thumbnail_max_source_bytes` (default 64 MiB), and non-positive sizes or unsupported types are skipped. Generation is attempted best-effort during `put` (failures are ignored) and swept by `thumbs` and scheduled maintenance. Previews are always regenerable from the original object; missing/failed previews are skipped on later sweeps

### Maintenance, metrics and logging

- **Maintenance tasks** are `scrub`, `gc`, and `thumbs`, each with an interval defaulting to 0 (disabled). Last-run times are persisted in `<data_dir>/maintenance.json` so the CLI and server agree on what is due; a cross-process lock file `<data_dir>/maintenance.lock` prevents concurrent runs (`maintain` reports skipped/busy and exits 1, the server logs and increments a skipped metric). Scheduled scrubs use `maintenance_scrub_checksum` and optionally trigger repair when `maintenance_repair` is true. The web server runs a background loop that sleeps 1s-5min until the next due task
- **Metrics** are rendered in Prometheus text format at `GET /metrics` (admin only) and combine catalog/usage gauges with in-process counters/gauges. Examples include `discstore_objects`, `discstore_chunks`, `discstore_locations`, `discstore_object_bytes`, `discstore_stored_bytes`, `discstore_used_bytes_total`, `discstore_volumes_unhealthy`, `discstore_volume_used_bytes`, `discstore_volume_healthy`, `discstore_guild_used_bytes`, `discstore_http_requests_total`, `discstore_discord_rate_limited_total`, `discstore_discord_retries_total`, `discstore_discord_unauthorized_total`, `discstore_maintenance_runs_total`, `discstore_maintenance_last_run_timestamp_seconds`, `discstore_maintenance_last_duration_seconds`, `discstore_maintenance_skipped_total`, and last-run scrub/repair/gc/thumbs gauges
- **Logging** is one JSON object per line to stderr: `{"ts": "...Z", "level": "info|warn|error", "event": "...", ...fields}`. HTTP requests log method, path without query string, status and duration in milliseconds; no credentials or bodies are logged

## Limits and caveats

- Discord caps each attachment at 20 MiB. With default `max_file_bytes` 20 MiB, chunks are 4-16 MiB (target 12 MiB), packs are at most about 4 MiB, and object size is capped at the selected volume's `max_file_bytes` (default 20 MiB). If Discord lowers the limit, a 413 shrinks the volume's persisted `max_file_bytes` and the object is re-chunked/retried on future puts (existing chunks already stored are unaffected)
- **No storage caps, warning thresholds or quota rejections** are imposed. Usage counters (`used_bytes` per volume/guild, `usage`, `/admin/usage`) are informational only. Discord may treat sustained heavy use as excessive or abusive usage at its discretion, and Discord may delete content or terminate the account at its discretion
- Discord is the only durable object store in Discord mode. There is no backup-grade guarantee; losing a channel, guild or Discord account can lose data. The local catalog can be rebuilt from Discord manifests while those attachments still exist. `rebuild` requires the Discord backend; `local` is for development and tests (and cannot use replication)
- The master key is required for every process (even local backend) and must remain available and stable. Losing it makes stored objects unreadable, and changing it makes existing wrapped keys undecryptable. Keep it in `DISCSTORE_MASTER_KEY`, never in the JSON config
- Manifests are stored as plaintext JSON attachments, so object names, sizes, hashes, chunk metadata and locations are visible to Discord/channel readers even though object bytes are encrypted. Attachment filenames also reveal chunk/pack hashes, sequence, codec and flags
- Current request handling buffers upload bodies in memory (HTTP upload/session complete) and object reads assemble bytes in memory (`get`/`read_range`); response streams are slice-based but each chunk is decrypted as a whole. Very large objects are bounded by the per-volume `max_file_bytes` limit
- Thumbnail generation depends on `magick`/`convert` and `ffmpeg` being installed; missing tools cause thumbnail outcomes to be `failed` or skipped. Thumbnails are derived, disposable and never replicated
- The API is unversioned and `discord_url_cache`/quarantine/deleted-location state live in the catalog SQLite database. A rebuild recreates core catalog tables from Discord; URL cache and quarantine state are adapter-level operational state
