exception Error of string

type db = Sqlite3.db
type t = { db : db; path : string }

let now () = Unix.gettimeofday ()
let d_text s = Sqlite3.Data.TEXT s
let d_int n = Sqlite3.Data.INT (Int64.of_int n)
let d_int64 n = Sqlite3.Data.INT n
let d_float f = Sqlite3.Data.FLOAT f
let d_bool b = Sqlite3.Data.INT (if b then 1L else 0L)

let d_opt_text = function
  | None -> Sqlite3.Data.NULL
  | Some s -> Sqlite3.Data.TEXT s

let check_rc rc =
  if not (Sqlite3.Rc.is_success rc) then
    raise (Error ("sqlite error: " ^ Sqlite3.Rc.to_string rc))

let exec_sql c sql =
  let rc = Sqlite3.exec c.db sql in
  check_rc rc

let query c sql params =
  let stmt = Sqlite3.prepare c.db sql in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.finalize stmt))
    (fun () ->
      check_rc (Sqlite3.bind_values stmt params);
      let rows = ref [] in
      let rec loop () =
        match Sqlite3.step stmt with
        | Sqlite3.Rc.ROW ->
            rows := Sqlite3.row_data stmt :: !rows;
            loop ()
        | Sqlite3.Rc.DONE -> ()
        | rc -> check_rc rc
      in
      loop ();
      List.rev !rows)

let execute c sql params =
  let stmt = Sqlite3.prepare c.db sql in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.finalize stmt))
    (fun () ->
      check_rc (Sqlite3.bind_values stmt params);
      let rec loop () =
        match Sqlite3.step stmt with
        | Sqlite3.Rc.DONE -> ()
        | Sqlite3.Rc.ROW -> loop ()
        | rc -> check_rc rc
      in
      loop ())

let with_tx c f =
  exec_sql c "BEGIN IMMEDIATE";
  try
    let result = f () in
    exec_sql c "COMMIT";
    result
  with exn ->
    (try exec_sql c "ROLLBACK" with _ -> ());
    raise exn

let text_of_data = function
  | Sqlite3.Data.TEXT s | Sqlite3.Data.BLOB s -> s
  | Sqlite3.Data.INT i -> Int64.to_string i
  | Sqlite3.Data.FLOAT f -> Printf.sprintf "%.17g" f
  | Sqlite3.Data.NULL | Sqlite3.Data.NONE -> failwith "unexpected NULL"

let req_text row i = text_of_data row.(i)

let opt_text row i =
  match row.(i) with
  | Sqlite3.Data.NULL | Sqlite3.Data.NONE -> None
  | data -> Some (text_of_data data)

let req_int row i =
  match row.(i) with
  | Sqlite3.Data.INT n -> Int64.to_int n
  | Sqlite3.Data.TEXT s -> int_of_string s
  | _ -> failwith "expected integer column"

let opt_int row i =
  match row.(i) with
  | Sqlite3.Data.NULL | Sqlite3.Data.NONE -> None
  | _ -> Some (req_int row i)

let req_int64 row i =
  match row.(i) with
  | Sqlite3.Data.INT n -> n
  | Sqlite3.Data.TEXT s -> Int64.of_string s
  | _ -> failwith "expected integer column"

let req_float row i =
  match row.(i) with
  | Sqlite3.Data.FLOAT f -> f
  | Sqlite3.Data.INT n -> Int64.to_float n
  | Sqlite3.Data.TEXT s -> float_of_string s
  | _ -> failwith "expected numeric column"

let opt_float row i =
  match row.(i) with
  | Sqlite3.Data.NULL | Sqlite3.Data.NONE -> None
  | _ -> Some (req_float row i)

let schema =
  {|
CREATE TABLE IF NOT EXISTS volumes (
  id TEXT PRIMARY KEY,
  guild_id TEXT NOT NULL DEFAULT '',
  channel_id TEXT NOT NULL DEFAULT '',
  max_file_bytes INTEGER NOT NULL,
  used_bytes INTEGER NOT NULL DEFAULT 0,
  health TEXT NOT NULL DEFAULT 'healthy',
  created_at REAL NOT NULL
);

CREATE TABLE IF NOT EXISTS objects (
  id TEXT PRIMARY KEY,
  owner TEXT NOT NULL DEFAULT 'local',
  name TEXT NOT NULL,
  size INTEGER NOT NULL,
  whole_hash TEXT NOT NULL,
  codec_summary TEXT NOT NULL,
  preview_ref TEXT,
  state TEXT NOT NULL DEFAULT 'committed',
  wrapped_key TEXT NOT NULL,
  created_at REAL NOT NULL
);

CREATE TABLE IF NOT EXISTS chunks (
  id TEXT PRIMARY KEY,
  plaintext_size INTEGER NOT NULL,
  stored_size INTEGER NOT NULL,
  codec INTEGER NOT NULL,
  nonce TEXT NOT NULL,
  key_ref TEXT NOT NULL,
  flags INTEGER NOT NULL DEFAULT 0,
  container_version INTEGER NOT NULL,
  created_at REAL NOT NULL
);

CREATE TABLE IF NOT EXISTS chunk_refs (
  chunk_id TEXT NOT NULL,
  object_id TEXT NOT NULL,
  ordinal INTEGER NOT NULL,
  PRIMARY KEY (object_id, ordinal)
);
CREATE INDEX IF NOT EXISTS chunk_refs_chunk_idx ON chunk_refs(chunk_id);

CREATE TABLE IF NOT EXISTS locations (
  chunk_id TEXT NOT NULL,
  volume_id TEXT NOT NULL,
  channel_id TEXT NOT NULL DEFAULT '',
  message_id TEXT NOT NULL DEFAULT '',
  attachment_id TEXT NOT NULL,
  replica_index INTEGER NOT NULL DEFAULT 0,
  verified_at REAL,
  state TEXT NOT NULL DEFAULT 'present',
  blob_name TEXT NOT NULL,
  pack_id TEXT,
  frame_offset INTEGER NOT NULL DEFAULT 0,
  frame_length INTEGER NOT NULL DEFAULT 0,
  PRIMARY KEY (chunk_id, volume_id, replica_index)
);
CREATE INDEX IF NOT EXISTS locations_pack_idx ON locations(pack_id);

CREATE TABLE IF NOT EXISTS intents (
  id TEXT PRIMARY KEY,
  object_id TEXT NOT NULL,
  chunk_ids TEXT NOT NULL,
  started_at REAL NOT NULL,
  kind TEXT NOT NULL DEFAULT 'object',
  blob_names TEXT NOT NULL DEFAULT '[]'
);

CREATE TABLE IF NOT EXISTS upload_sessions (
  id TEXT PRIMARY KEY,
  object_id TEXT,
  owner TEXT NOT NULL DEFAULT 'local',
  name TEXT NOT NULL,
  acknowledged_offset INTEGER NOT NULL DEFAULT 0,
  chunk_plan TEXT NOT NULL DEFAULT '[]',
  expires_at REAL NOT NULL,
  created_at REAL NOT NULL
);

CREATE TABLE IF NOT EXISTS packs (
  id TEXT PRIMARY KEY,
  volume_id TEXT NOT NULL,
  blob_name TEXT NOT NULL,
  blob_location TEXT NOT NULL,
  sealed INTEGER NOT NULL DEFAULT 0,
  member_count INTEGER NOT NULL DEFAULT 0,
  total_bytes INTEGER NOT NULL DEFAULT 0,
  blob_size INTEGER NOT NULL DEFAULT 0,
  created_at REAL NOT NULL,
  updated_at REAL NOT NULL
);

CREATE TABLE IF NOT EXISTS pack_members (
  pack_id TEXT NOT NULL,
  chunk_id TEXT NOT NULL,
  ordinal INTEGER NOT NULL,
  frame_offset INTEGER NOT NULL,
  frame_length INTEGER NOT NULL,
  PRIMARY KEY (pack_id, chunk_id)
);
CREATE INDEX IF NOT EXISTS pack_members_pack_idx ON pack_members(pack_id, ordinal);
CREATE INDEX IF NOT EXISTS pack_members_chunk_idx ON pack_members(chunk_id);

CREATE TABLE IF NOT EXISTS manifests (
  object_id TEXT PRIMARY KEY,
  volume_id TEXT NOT NULL,
  channel_id TEXT NOT NULL DEFAULT '',
  message_id TEXT NOT NULL DEFAULT '',
  attachment_id TEXT NOT NULL,
  blob_name TEXT NOT NULL,
  created_at REAL NOT NULL
);

CREATE TABLE IF NOT EXISTS users (
  id TEXT PRIMARY KEY,
  username TEXT NOT NULL UNIQUE,
  password_hash TEXT NOT NULL,
  role TEXT NOT NULL DEFAULT 'user',
  created_at REAL NOT NULL
);

CREATE TABLE IF NOT EXISTS sessions (
  token_hash TEXT PRIMARY KEY,
  user_id TEXT NOT NULL,
  created_at REAL NOT NULL,
  expires_at REAL NOT NULL
);
CREATE INDEX IF NOT EXISTS sessions_user_idx ON sessions(user_id);
CREATE INDEX IF NOT EXISTS sessions_expires_idx ON sessions(expires_at);

CREATE TABLE IF NOT EXISTS api_keys (
  id TEXT PRIMARY KEY,
  key_hash TEXT NOT NULL UNIQUE,
  label TEXT NOT NULL DEFAULT '',
  user_id TEXT NOT NULL,
  created_at REAL NOT NULL,
  revoked INTEGER NOT NULL DEFAULT 0,
  revoked_at REAL
);
CREATE INDEX IF NOT EXISTS api_keys_user_idx ON api_keys(user_id);
CREATE INDEX IF NOT EXISTS api_keys_hash_idx ON api_keys(key_hash);
|}

let open_ path =
  let db = Sqlite3.db_open path in
  Sqlite3.busy_timeout db 5000;
  let c = { db; path } in
  exec_sql c "PRAGMA journal_mode=WAL";
  exec_sql c "PRAGMA synchronous=NORMAL";
  exec_sql c "PRAGMA foreign_keys=ON";
  exec_sql c schema;
  c

let close c = ignore (Sqlite3.db_close c.db)

let journal_mode c =
  match query c "PRAGMA journal_mode" [] with
  | [ row ] -> String.lowercase_ascii (req_text row 0)
  | _ -> ""

type volume = {
  id : string;
  guild_id : string;
  channel_id : string;
  max_file_bytes : int;
  used_bytes : int;
  health : string;
  created_at : float;
}

let volume_of_row row =
  {
    id = req_text row 0;
    guild_id = req_text row 1;
    channel_id = req_text row 2;
    max_file_bytes = req_int row 3;
    used_bytes = req_int row 4;
    health = req_text row 5;
    created_at = req_float row 6;
  }

let volume_columns =
  "id, guild_id, channel_id, max_file_bytes, used_bytes, health, created_at"

let add_volume c ~id ~guild_id ~channel_id ~max_file_bytes =
  let created_at = now () in
  execute c
    "INSERT INTO volumes (id, guild_id, channel_id, max_file_bytes, \
     used_bytes, health, created_at) VALUES (?, ?, ?, ?, 0, 'healthy', ?)"
    [
      d_text id;
      d_text guild_id;
      d_text channel_id;
      d_int max_file_bytes;
      d_float created_at;
    ];
  {
    id;
    guild_id;
    channel_id;
    max_file_bytes;
    used_bytes = 0;
    health = "healthy";
    created_at;
  }

let get_volume c id =
  match
    query c
      ("SELECT " ^ volume_columns ^ " FROM volumes WHERE id = ?")
      [ d_text id ]
  with
  | [] -> None
  | row :: _ -> Some (volume_of_row row)

let list_volumes c =
  query c
    ("SELECT " ^ volume_columns ^ " FROM volumes ORDER BY created_at, id")
    []
  |> List.map volume_of_row

let get_volume_by_channel c channel_id =
  match
    query c
      ("SELECT " ^ volume_columns
     ^ " FROM volumes WHERE channel_id = ? ORDER BY created_at, id LIMIT 1")
      [ d_text channel_id ]
  with
  | [] -> None
  | row :: _ -> Some (volume_of_row row)

let upsert_volume c ~id ~guild_id ~channel_id ~max_file_bytes =
  let created_at = now () in
  execute c
    "INSERT INTO volumes (id, guild_id, channel_id, max_file_bytes, \
     used_bytes, health, created_at) VALUES (?, ?, ?, ?, 0, 'healthy', ?) \
     ON CONFLICT(id) DO UPDATE SET guild_id = CASE WHEN volumes.guild_id = '' \
     THEN excluded.guild_id ELSE volumes.guild_id END, channel_id = CASE WHEN \
     volumes.channel_id = '' THEN excluded.channel_id ELSE volumes.channel_id \
     END, max_file_bytes = CASE WHEN volumes.max_file_bytes <= 0 THEN \
     excluded.max_file_bytes ELSE volumes.max_file_bytes END"
    [
      d_text id;
      d_text guild_id;
      d_text channel_id;
      d_int max_file_bytes;
      d_float created_at;
    ];
  match get_volume c id with
  | Some volume -> volume
  | None -> raise (Error ("failed to upsert volume " ^ id))

let pick_volume c =
  match
    query c
      ("SELECT " ^ volume_columns
     ^ " FROM volumes WHERE health = 'healthy' ORDER BY created_at, id LIMIT 1"
      )
      []
  with
  | [] -> None
  | row :: _ -> Some (volume_of_row row)

let update_volume_used c ~id ~delta =
  execute c
    "UPDATE volumes SET used_bytes = MAX(0, used_bytes + ?) WHERE id = ?"
    [ d_int delta; d_text id ]

let set_volume_health c ~id ~health =
  execute c "UPDATE volumes SET health = ? WHERE id = ?"
    [ d_text health; d_text id ]

type chunk = {
  id : string;
  plaintext_size : int;
  stored_size : int;
  codec : Codec.t;
  nonce : string;
  key_ref : string;
  flags : int;
  container_version : int;
  created_at : float;
}

let chunk_columns =
  "id, plaintext_size, stored_size, codec, nonce, key_ref, flags, \
   container_version, created_at"

let chunk_of_row row =
  let codec =
    match Codec.of_int (req_int row 3) with
    | Some codec -> codec
    | None -> failwith "invalid codec in chunks table"
  in
  {
    id = req_text row 0;
    plaintext_size = req_int row 1;
    stored_size = req_int row 2;
    codec;
    nonce = req_text row 4;
    key_ref = req_text row 5;
    flags = req_int row 6;
    container_version = req_int row 7;
    created_at = req_float row 8;
  }

let get_chunk c id =
  match
    query c
      ("SELECT " ^ chunk_columns ^ " FROM chunks WHERE id = ?")
      [ d_text id ]
  with
  | [] -> None
  | row :: _ -> Some (chunk_of_row row)

let list_chunks c =
  query c ("SELECT " ^ chunk_columns ^ " FROM chunks ORDER BY id") []
  |> List.map chunk_of_row

let insert_chunk c chunk =
  execute c
    "INSERT INTO chunks (id, plaintext_size, stored_size, codec, nonce, \
     key_ref, flags, container_version, created_at) VALUES (?, ?, ?, ?, ?, ?, \
     ?, ?, ?)"
    [
      d_text chunk.id;
      d_int chunk.plaintext_size;
      d_int chunk.stored_size;
      d_int (Codec.to_int chunk.codec);
      d_text chunk.nonce;
      d_text chunk.key_ref;
      d_int chunk.flags;
      d_int chunk.container_version;
      d_float chunk.created_at;
    ]

let upsert_chunk c chunk =
  execute c
    "INSERT INTO chunks (id, plaintext_size, stored_size, codec, nonce, \
     key_ref, flags, container_version, created_at) VALUES (?, ?, ?, ?, ?, ?, \
     ?, ?, ?) ON CONFLICT(id) DO UPDATE SET plaintext_size = \
     excluded.plaintext_size, stored_size = excluded.stored_size, codec = \
     excluded.codec, nonce = excluded.nonce, key_ref = excluded.key_ref, flags \
     = excluded.flags, container_version = excluded.container_version"
    [
      d_text chunk.id;
      d_int chunk.plaintext_size;
      d_int chunk.stored_size;
      d_int (Codec.to_int chunk.codec);
      d_text chunk.nonce;
      d_text chunk.key_ref;
      d_int chunk.flags;
      d_int chunk.container_version;
      d_float chunk.created_at;
    ]

let delete_chunk c id =
  execute c "DELETE FROM chunks WHERE id = ?" [ d_text id ]

let add_chunk_ref c ~chunk_id ~object_id ~ordinal =
  execute c
    "INSERT INTO chunk_refs (chunk_id, object_id, ordinal) VALUES (?, ?, ?)"
    [ d_text chunk_id; d_text object_id; d_int ordinal ]

let upsert_chunk_ref c ~chunk_id ~object_id ~ordinal =
  execute c
    "INSERT INTO chunk_refs (chunk_id, object_id, ordinal) VALUES (?, ?, ?) \
     ON CONFLICT(object_id, ordinal) DO UPDATE SET chunk_id = \
     excluded.chunk_id"
    [ d_text chunk_id; d_text object_id; d_int ordinal ]

let chunk_ref_count c chunk_id =
  match
    query c "SELECT COUNT(*) FROM chunk_refs WHERE chunk_id = ?"
      [ d_text chunk_id ]
  with
  | [ row ] -> req_int row 0
  | _ -> 0

let has_present_location c chunk_id =
  match
    query c
      "SELECT COUNT(*) FROM locations WHERE chunk_id = ? AND state = 'present' \
       AND attachment_id <> ''"
      [ d_text chunk_id ]
  with
  | [ row ] -> req_int row 0 > 0
  | _ -> false

let chunks_without_refs c =
  query c
    ("SELECT " ^ chunk_columns
   ^ " FROM chunks c WHERE NOT EXISTS (SELECT 1 FROM chunk_refs r WHERE \
      r.chunk_id = c.id) AND NOT EXISTS (SELECT 1 FROM objects o WHERE \
      o.preview_ref = c.id)")
    []
  |> List.map chunk_of_row

type location = {
  chunk_id : string;
  volume_id : string;
  channel_id : string;
  message_id : string;
  attachment_id : string;
  replica_index : int;
  verified_at : float option;
  state : string;
  blob_name : string;
  pack_id : string option;
  frame_offset : int;
  frame_length : int;
}

let location_columns =
  "chunk_id, volume_id, channel_id, message_id, attachment_id, replica_index, \
   verified_at, state, blob_name, pack_id, frame_offset, frame_length"

let location_of_row row =
  {
    chunk_id = req_text row 0;
    volume_id = req_text row 1;
    channel_id = req_text row 2;
    message_id = req_text row 3;
    attachment_id = req_text row 4;
    replica_index = req_int row 5;
    verified_at = opt_float row 6;
    state = req_text row 7;
    blob_name = req_text row 8;
    pack_id = opt_text row 9;
    frame_offset = req_int row 10;
    frame_length = req_int row 11;
  }

let get_locations c chunk_id =
  query c
    ("SELECT " ^ location_columns
   ^ " FROM locations WHERE chunk_id = ? ORDER BY replica_index")
    [ d_text chunk_id ]
  |> List.map location_of_row

let list_locations c =
  query c
    ("SELECT " ^ location_columns
   ^ " FROM locations ORDER BY chunk_id, replica_index")
    []
  |> List.map location_of_row

let insert_location c loc =
  execute c
    "INSERT INTO locations (chunk_id, volume_id, channel_id, message_id, \
     attachment_id, replica_index, verified_at, state, blob_name, pack_id, \
     frame_offset, frame_length) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    [
      d_text loc.chunk_id;
      d_text loc.volume_id;
      d_text loc.channel_id;
      d_text loc.message_id;
      d_text loc.attachment_id;
      d_int loc.replica_index;
      (match loc.verified_at with
      | None -> Sqlite3.Data.NULL
      | Some f -> d_float f);
      d_text loc.state;
      d_text loc.blob_name;
      d_opt_text loc.pack_id;
      d_int loc.frame_offset;
      d_int loc.frame_length;
    ]

let upsert_location c loc =
  execute c
    "INSERT INTO locations (chunk_id, volume_id, channel_id, message_id, \
     attachment_id, replica_index, verified_at, state, blob_name, pack_id, \
     frame_offset, frame_length) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) \
     ON CONFLICT(chunk_id, volume_id, replica_index) DO UPDATE SET channel_id \
     = excluded.channel_id, message_id = excluded.message_id, attachment_id = \
     excluded.attachment_id, verified_at = excluded.verified_at, state = \
     excluded.state, blob_name = excluded.blob_name, pack_id = \
     excluded.pack_id, frame_offset = excluded.frame_offset, frame_length = \
     excluded.frame_length"
    [
      d_text loc.chunk_id;
      d_text loc.volume_id;
      d_text loc.channel_id;
      d_text loc.message_id;
      d_text loc.attachment_id;
      d_int loc.replica_index;
      (match loc.verified_at with
      | None -> Sqlite3.Data.NULL
      | Some f -> d_float f);
      d_text loc.state;
      d_text loc.blob_name;
      d_opt_text loc.pack_id;
      d_int loc.frame_offset;
      d_int loc.frame_length;
    ]

let delete_locations_for_chunk c chunk_id =
  execute c "DELETE FROM locations WHERE chunk_id = ?" [ d_text chunk_id ]

let update_pack_locations c ~pack_id ~blob_location ~blob_name =
  execute c
    "UPDATE locations SET attachment_id = ?, blob_name = ? WHERE pack_id = ? \
     AND replica_index = 0"
    [ d_text blob_location; d_text blob_name; d_text pack_id ]

let update_pack_replica_locations c ~pack_id ~replica_index ~volume_id
    ~channel_id ~message_id ~blob_location ~blob_name ~verified_at =
  execute c
    "UPDATE locations SET volume_id = ?, channel_id = ?, message_id = ?, \
     attachment_id = ?, blob_name = ?, verified_at = ?, state = 'present' \
     WHERE pack_id = ? AND replica_index = ?"
    [
      d_text volume_id;
      d_text channel_id;
      d_text message_id;
      d_text blob_location;
      d_text blob_name;
      d_float verified_at;
      d_text pack_id;
      d_int replica_index;
    ]

let mark_location_missing c ~chunk_id ~volume_id ~replica_index =
  execute c
    "UPDATE locations SET state = 'missing' WHERE chunk_id = ? AND volume_id = \
     ? AND replica_index = ?"
    [ d_text chunk_id; d_text volume_id; d_int replica_index ]

let set_location_verified c ~chunk_id ~volume_id ~replica_index ~verified_at =
  execute c
    "UPDATE locations SET verified_at = ?, state = 'present' WHERE chunk_id = \
     ? AND volume_id = ? AND replica_index = ?"
    [
      d_float verified_at;
      d_text chunk_id;
      d_text volume_id;
      d_int replica_index;
    ]

type object_info = {
  id : string;
  owner : string;
  name : string;
  size : int;
  whole_hash : string;
  codec_summary : string;
  preview_ref : string option;
  state : string;
  wrapped_key : string;
  created_at : float;
}

let object_columns =
  "id, owner, name, size, whole_hash, codec_summary, preview_ref, state, \
   wrapped_key, created_at"

let object_of_row row =
  {
    id = req_text row 0;
    owner = req_text row 1;
    name = req_text row 2;
    size = req_int row 3;
    whole_hash = req_text row 4;
    codec_summary = req_text row 5;
    preview_ref = opt_text row 6;
    state = req_text row 7;
    wrapped_key = req_text row 8;
    created_at = req_float row 9;
  }

let insert_object c obj =
  execute c
    "INSERT INTO objects (id, owner, name, size, whole_hash, codec_summary, \
     preview_ref, state, wrapped_key, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, \
     ?, ?, ?)"
    [
      d_text obj.id;
      d_text obj.owner;
      d_text obj.name;
      d_int obj.size;
      d_text obj.whole_hash;
      d_text obj.codec_summary;
      d_opt_text obj.preview_ref;
      d_text obj.state;
      d_text obj.wrapped_key;
      d_float obj.created_at;
    ]

let upsert_object c obj =
  execute c
    "INSERT INTO objects (id, owner, name, size, whole_hash, codec_summary, \
     preview_ref, state, wrapped_key, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, \
     ?, ?, ?) ON CONFLICT(id) DO UPDATE SET owner = CASE WHEN objects.owner = \
     'local' THEN excluded.owner ELSE objects.owner END, name = \
     excluded.name, size = excluded.size, whole_hash = excluded.whole_hash, \
     codec_summary = excluded.codec_summary, state = excluded.state, \
     wrapped_key = excluded.wrapped_key, created_at = excluded.created_at"
    [
      d_text obj.id;
      d_text obj.owner;
      d_text obj.name;
      d_int obj.size;
      d_text obj.whole_hash;
      d_text obj.codec_summary;
      d_opt_text obj.preview_ref;
      d_text obj.state;
      d_text obj.wrapped_key;
      d_float obj.created_at;
    ]

let get_object c id =
  match
    query c
      ("SELECT " ^ object_columns ^ " FROM objects WHERE id = ?")
      [ d_text id ]
  with
  | [] -> None
  | row :: _ -> Some (object_of_row row)

let list_objects c =
  query c
    ("SELECT " ^ object_columns ^ " FROM objects ORDER BY created_at, id")
    []
  |> List.map object_of_row

let delete_object c id =
  with_tx c (fun () ->
      execute c "DELETE FROM chunk_refs WHERE object_id = ?" [ d_text id ];
      execute c "DELETE FROM manifests WHERE object_id = ?" [ d_text id ];
      execute c "DELETE FROM objects WHERE id = ?" [ d_text id ];
      Sqlite3.changes c.db > 0)

let object_chunk_ids c object_id =
  query c "SELECT chunk_id FROM chunk_refs WHERE object_id = ? ORDER BY ordinal"
    [ d_text object_id ]
  |> List.map (fun row -> req_text row 0)

let prefixed prefix columns =
  columns |> String.split_on_char ','
  |> List.map (fun col -> prefix ^ String.trim col)
  |> String.concat ", "

let object_chunks c object_id =
  query c
    ("SELECT "
    ^ prefixed "c." chunk_columns
    ^ " FROM chunk_refs r JOIN chunks c ON c.id = r.chunk_id WHERE r.object_id \
       = ? ORDER BY r.ordinal")
    [ d_text object_id ]
  |> List.map chunk_of_row

let set_preview_ref c ~object_id ~preview_ref =
  (match preview_ref with
  | None -> ()
  | Some chunk_id ->
      let count =
        match
          query c
            "SELECT COUNT(*) FROM chunk_refs WHERE object_id = ? AND chunk_id \
             = ?"
            [ d_text object_id; d_text chunk_id ]
        with
        | [ row ] -> req_int row 0
        | _ -> 0
      in
      if count > 0 then
        raise
          (Error
             "preview_ref must not be part of an object's ordered chunk list"));
  execute c "UPDATE objects SET preview_ref = ? WHERE id = ?"
    [ d_opt_text preview_ref; d_text object_id ]

type intent = {
  id : string;
  object_id : string;
  chunk_ids : string list;
  started_at : float;
  kind : string;
  blob_names : string list;
}

let list_to_json xs =
  Yojson.Basic.to_string (`List (List.map (fun s -> `String s) xs))

let json_to_list s =
  match Yojson.Basic.from_string s with
  | `List items ->
      List.filter_map (function `String s -> Some s | _ -> None) items
  | _ -> []

let intent_of_row row =
  {
    id = req_text row 0;
    object_id = req_text row 1;
    chunk_ids = json_to_list (req_text row 2);
    started_at = req_float row 3;
    kind = req_text row 4;
    blob_names = json_to_list (req_text row 5);
  }

let intent_columns = "id, object_id, chunk_ids, started_at, kind, blob_names"

let insert_intent c intent =
  execute c
    "INSERT INTO intents (id, object_id, chunk_ids, started_at, kind, \
     blob_names) VALUES (?, ?, ?, ?, ?, ?)"
    [
      d_text intent.id;
      d_text intent.object_id;
      d_text (list_to_json intent.chunk_ids);
      d_float intent.started_at;
      d_text intent.kind;
      d_text (list_to_json intent.blob_names);
    ]

let delete_intent c id =
  execute c "DELETE FROM intents WHERE id = ?" [ d_text id ]

let list_intents c =
  query c
    ("SELECT " ^ intent_columns ^ " FROM intents ORDER BY started_at, id")
    []
  |> List.map intent_of_row

let expire_intents c ~cutoff =
  let expired =
    query c
      ("SELECT " ^ intent_columns
     ^ " FROM intents WHERE started_at <= ? ORDER BY started_at, id")
      [ d_float cutoff ]
    |> List.map intent_of_row
  in
  List.iter (fun intent -> delete_intent c intent.id) expired;
  expired

type pack = {
  id : string;
  volume_id : string;
  blob_name : string;
  blob_location : string;
  sealed : bool;
  member_count : int;
  total_bytes : int;
  blob_size : int;
  created_at : float;
  updated_at : float;
}

let pack_columns =
  "id, volume_id, blob_name, blob_location, sealed, member_count, total_bytes, \
   blob_size, created_at, updated_at"

let pack_of_row row =
  {
    id = req_text row 0;
    volume_id = req_text row 1;
    blob_name = req_text row 2;
    blob_location = req_text row 3;
    sealed = req_int row 4 <> 0;
    member_count = req_int row 5;
    total_bytes = req_int row 6;
    blob_size = req_int row 7;
    created_at = req_float row 8;
    updated_at = req_float row 9;
  }

let get_pack c id =
  match
    query c
      ("SELECT " ^ pack_columns ^ " FROM packs WHERE id = ?")
      [ d_text id ]
  with
  | [] -> None
  | row :: _ -> Some (pack_of_row row)

let list_packs c =
  query c ("SELECT " ^ pack_columns ^ " FROM packs ORDER BY created_at, id") []
  |> List.map pack_of_row

let get_open_pack c volume_id =
  match
    query c
      ("SELECT " ^ pack_columns
     ^ " FROM packs WHERE volume_id = ? AND sealed = 0 ORDER BY created_at \
        DESC LIMIT 1")
      [ d_text volume_id ]
  with
  | [] -> None
  | row :: _ -> Some (pack_of_row row)

let upsert_pack c pack =
  execute c
    "INSERT INTO packs (id, volume_id, blob_name, blob_location, sealed, \
     member_count, total_bytes, blob_size, created_at, updated_at) VALUES (?, \
     ?, ?, ?, ?, ?, ?, ?, ?, ?) ON CONFLICT(id) DO UPDATE SET volume_id = \
     excluded.volume_id, blob_name = excluded.blob_name, blob_location = \
     excluded.blob_location, sealed = excluded.sealed, member_count = \
     excluded.member_count, total_bytes = excluded.total_bytes, blob_size = \
     excluded.blob_size, updated_at = excluded.updated_at"
    [
      d_text pack.id;
      d_text pack.volume_id;
      d_text pack.blob_name;
      d_text pack.blob_location;
      d_bool pack.sealed;
      d_int pack.member_count;
      d_int pack.total_bytes;
      d_int pack.blob_size;
      d_float pack.created_at;
      d_float pack.updated_at;
    ]

let insert_pack c pack =
  execute c
    "INSERT INTO packs (id, volume_id, blob_name, blob_location, sealed, \
     member_count, total_bytes, blob_size, created_at, updated_at) VALUES (?, \
     ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    [
      d_text pack.id;
      d_text pack.volume_id;
      d_text pack.blob_name;
      d_text pack.blob_location;
      d_bool pack.sealed;
      d_int pack.member_count;
      d_int pack.total_bytes;
      d_int pack.blob_size;
      d_float pack.created_at;
      d_float pack.updated_at;
    ]

let update_pack c pack =
  execute c
    "UPDATE packs SET blob_name = ?, blob_location = ?, sealed = ?, \
     member_count = ?, total_bytes = ?, blob_size = ?, updated_at = ? WHERE id \
     = ?"
    [
      d_text pack.blob_name;
      d_text pack.blob_location;
      d_bool pack.sealed;
      d_int pack.member_count;
      d_int pack.total_bytes;
      d_int pack.blob_size;
      d_float pack.updated_at;
      d_text pack.id;
    ]

let delete_pack c id = execute c "DELETE FROM packs WHERE id = ?" [ d_text id ]

type pack_member = {
  pack_id : string;
  chunk_id : string;
  ordinal : int;
  frame_offset : int;
  frame_length : int;
}

let member_columns = "pack_id, chunk_id, ordinal, frame_offset, frame_length"

let member_of_row row =
  {
    pack_id = req_text row 0;
    chunk_id = req_text row 1;
    ordinal = req_int row 2;
    frame_offset = req_int row 3;
    frame_length = req_int row 4;
  }

let get_pack_members c pack_id =
  query c
    ("SELECT " ^ member_columns
   ^ " FROM pack_members WHERE pack_id = ? ORDER BY ordinal")
    [ d_text pack_id ]
  |> List.map member_of_row

let list_pack_members c =
  query c
    ("SELECT " ^ member_columns ^ " FROM pack_members ORDER BY pack_id, ordinal")
    []
  |> List.map member_of_row

let get_pack_member c ~pack_id ~chunk_id =
  match
    query c
      ("SELECT " ^ member_columns
     ^ " FROM pack_members WHERE pack_id = ? AND chunk_id = ?")
      [ d_text pack_id; d_text chunk_id ]
  with
  | [] -> None
  | row :: _ -> Some (member_of_row row)

let insert_pack_member c m =
  execute c
    "INSERT INTO pack_members (pack_id, chunk_id, ordinal, frame_offset, \
     frame_length) VALUES (?, ?, ?, ?, ?)"
    [
      d_text m.pack_id;
      d_text m.chunk_id;
      d_int m.ordinal;
      d_int m.frame_offset;
      d_int m.frame_length;
    ]

let upsert_pack_member c m =
  execute c
    "INSERT INTO pack_members (pack_id, chunk_id, ordinal, frame_offset, \
     frame_length) VALUES (?, ?, ?, ?, ?) ON CONFLICT(pack_id, chunk_id) DO \
     UPDATE SET ordinal = excluded.ordinal, frame_offset = excluded.frame_offset, \
     frame_length = excluded.frame_length"
    [
      d_text m.pack_id;
      d_text m.chunk_id;
      d_int m.ordinal;
      d_int m.frame_offset;
      d_int m.frame_length;
    ]

let delete_pack_member c ~pack_id ~chunk_id =
  execute c "DELETE FROM pack_members WHERE pack_id = ? AND chunk_id = ?"
    [ d_text pack_id; d_text chunk_id ]

let packs_for_chunk c chunk_id =
  query c "SELECT pack_id FROM pack_members WHERE chunk_id = ?"
    [ d_text chunk_id ]
  |> List.map (fun row -> req_text row 0)

let pack_member_count c pack_id =
  match
    query c "SELECT COUNT(*) FROM pack_members WHERE pack_id = ?"
      [ d_text pack_id ]
  with
  | [ row ] -> req_int row 0
  | _ -> 0

let pack_live_bytes c pack_id =
  match
    query c
      "SELECT COALESCE(SUM(frame_length), 0) FROM pack_members WHERE pack_id = \
       ?"
      [ d_text pack_id ]
  with
  | [ row ] -> req_int row 0
  | _ -> 0

let update_pack_counts c ~pack_id ~member_count ~total_bytes =
  execute c "UPDATE packs SET member_count = ?, total_bytes = ? WHERE id = ?"
    [ d_int member_count; d_int total_bytes; d_text pack_id ]


type manifest = {
  object_id : string;
  volume_id : string;
  channel_id : string;
  message_id : string;
  attachment_id : string;
  blob_name : string;
  created_at : float;
}

let manifest_columns =
  "object_id, volume_id, channel_id, message_id, attachment_id, blob_name, \
   created_at"

let manifest_of_row row =
  {
    object_id = req_text row 0;
    volume_id = req_text row 1;
    channel_id = req_text row 2;
    message_id = req_text row 3;
    attachment_id = req_text row 4;
    blob_name = req_text row 5;
    created_at = req_float row 6;
  }

let insert_manifest c manifest =
  execute c
    "INSERT INTO manifests (object_id, volume_id, channel_id, message_id, \
     attachment_id, blob_name, created_at) VALUES (?, ?, ?, ?, ?, ?, ?)"
    [
      d_text manifest.object_id;
      d_text manifest.volume_id;
      d_text manifest.channel_id;
      d_text manifest.message_id;
      d_text manifest.attachment_id;
      d_text manifest.blob_name;
      d_float manifest.created_at;
    ]

let upsert_manifest c manifest =
  execute c
    "INSERT INTO manifests (object_id, volume_id, channel_id, message_id, \
     attachment_id, blob_name, created_at) VALUES (?, ?, ?, ?, ?, ?, ?) ON \
     CONFLICT(object_id) DO UPDATE SET volume_id = excluded.volume_id, \
     channel_id = excluded.channel_id, message_id = excluded.message_id, \
     attachment_id = excluded.attachment_id, blob_name = excluded.blob_name, \
     created_at = excluded.created_at"
    [
      d_text manifest.object_id;
      d_text manifest.volume_id;
      d_text manifest.channel_id;
      d_text manifest.message_id;
      d_text manifest.attachment_id;
      d_text manifest.blob_name;
      d_float manifest.created_at;
    ]

let get_manifest c object_id =
  match
    query c
      ("SELECT " ^ manifest_columns ^ " FROM manifests WHERE object_id = ?")
      [ d_text object_id ]
  with
  | [] -> None
  | row :: _ -> Some (manifest_of_row row)

let list_manifests c =
  query c
    ("SELECT " ^ manifest_columns ^ " FROM manifests ORDER BY created_at, \
      object_id")
    []
  |> List.map manifest_of_row

let delete_manifest c object_id =
  execute c "DELETE FROM manifests WHERE object_id = ?" [ d_text object_id ]

type user = {
  id : string;
  username : string;
  password_hash : string;
  role : string;
  created_at : float;
}

let user_columns = "id, username, password_hash, role, created_at"

let user_of_row row =
  {
    id = req_text row 0;
    username = req_text row 1;
    password_hash = req_text row 2;
    role = req_text row 3;
    created_at = req_float row 4;
  }

let add_user c ~id ~username ~password_hash ~role =
  let created_at = now () in
  execute c
    "INSERT INTO users (id, username, password_hash, role, created_at) VALUES \
     (?, ?, ?, ?, ?)"
    [
      d_text id;
      d_text username;
      d_text password_hash;
      d_text role;
      d_float created_at;
    ];
  { id; username; password_hash; role; created_at }

let get_user c id =
  match
    query c ("SELECT " ^ user_columns ^ " FROM users WHERE id = ?") [ d_text id ]
  with
  | [] -> None
  | row :: _ -> Some (user_of_row row)

let get_user_by_username c username =
  match
    query c
      ("SELECT " ^ user_columns ^ " FROM users WHERE username = ?")
      [ d_text username ]
  with
  | [] -> None
  | row :: _ -> Some (user_of_row row)

let list_users c =
  query c ("SELECT " ^ user_columns ^ " FROM users ORDER BY created_at, id") []
  |> List.map user_of_row

let update_user_password c ~id ~password_hash =
  execute c "UPDATE users SET password_hash = ? WHERE id = ?"
    [ d_text password_hash; d_text id ]

let delete_user c id =
  with_tx c (fun () ->
      execute c "DELETE FROM sessions WHERE user_id = ?" [ d_text id ];
      execute c "DELETE FROM api_keys WHERE user_id = ?" [ d_text id ];
      execute c "DELETE FROM users WHERE id = ?" [ d_text id ];
      Sqlite3.changes c.db > 0)

type session = {
  token_hash : string;
  user_id : string;
  created_at : float;
  expires_at : float;
}

let session_columns = "token_hash, user_id, created_at, expires_at"

let session_of_row row =
  {
    token_hash = req_text row 0;
    user_id = req_text row 1;
    created_at = req_float row 2;
    expires_at = req_float row 3;
  }

let insert_session c session =
  execute c
    "INSERT INTO sessions (token_hash, user_id, created_at, expires_at) VALUES \
     (?, ?, ?, ?)"
    [
      d_text session.token_hash;
      d_text session.user_id;
      d_float session.created_at;
      d_float session.expires_at;
    ]

let get_session c token_hash =
  match
    query c
      ("SELECT " ^ session_columns ^ " FROM sessions WHERE token_hash = ?")
      [ d_text token_hash ]
  with
  | [] -> None
  | row :: _ -> Some (session_of_row row)

let delete_session c token_hash =
  execute c "DELETE FROM sessions WHERE token_hash = ?" [ d_text token_hash ]

let delete_expired_sessions c ~now =
  execute c "DELETE FROM sessions WHERE expires_at <= ?" [ d_float now ]

type api_key = {
  id : string;
  key_hash : string;
  label : string;
  user_id : string;
  revoked : bool;
  created_at : float;
  revoked_at : float option;
}

let api_key_columns =
  "id, key_hash, label, user_id, revoked, created_at, revoked_at"

let api_key_of_row row =
  {
    id = req_text row 0;
    key_hash = req_text row 1;
    label = req_text row 2;
    user_id = req_text row 3;
    revoked = req_int row 4 <> 0;
    created_at = req_float row 5;
    revoked_at = opt_float row 6;
  }

let add_api_key c ~id ~key_hash ~label ~user_id =
  let created_at = now () in
  execute c
    "INSERT INTO api_keys (id, key_hash, label, user_id, revoked, created_at, \
     revoked_at) VALUES (?, ?, ?, ?, 0, ?, NULL)"
    [
      d_text id;
      d_text key_hash;
      d_text label;
      d_text user_id;
      d_float created_at;
    ];
  {
    id;
    key_hash;
    label;
    user_id;
    revoked = false;
    created_at;
    revoked_at = None;
  }

let get_api_key c id =
  match
    query c
      ("SELECT " ^ api_key_columns ^ " FROM api_keys WHERE id = ?")
      [ d_text id ]
  with
  | [] -> None
  | row :: _ -> Some (api_key_of_row row)

let get_api_key_by_hash c key_hash =
  match
    query c
      ("SELECT " ^ api_key_columns ^ " FROM api_keys WHERE key_hash = ?")
      [ d_text key_hash ]
  with
  | [] -> None
  | row :: _ -> Some (api_key_of_row row)

let list_api_keys c =
  query c
    ("SELECT " ^ api_key_columns
   ^ " FROM api_keys ORDER BY created_at, id")
    []
  |> List.map api_key_of_row

let revoke_api_key c ~id ~revoked_at =
  execute c "UPDATE api_keys SET revoked = 1, revoked_at = ? WHERE id = ?"
    [ d_float revoked_at; d_text id ];
  Sqlite3.changes c.db > 0

type upload_session = {
  id : string;
  object_id : string option;
  owner : string;
  name : string;
  acknowledged_offset : int;
  chunk_plan : string;
  expires_at : float;
  created_at : float;
}

let upload_session_columns =
  "id, object_id, owner, name, acknowledged_offset, chunk_plan, expires_at, \
   created_at"

let upload_session_of_row row =
  {
    id = req_text row 0;
    object_id = opt_text row 1;
    owner = req_text row 2;
    name = req_text row 3;
    acknowledged_offset = req_int row 4;
    chunk_plan = req_text row 5;
    expires_at = req_float row 6;
    created_at = req_float row 7;
  }

let insert_upload_session c session =
  execute c
    "INSERT INTO upload_sessions (id, object_id, owner, name, \
     acknowledged_offset, chunk_plan, expires_at, created_at) VALUES (?, ?, ?, \
     ?, ?, ?, ?, ?)"
    [
      d_text session.id;
      d_opt_text session.object_id;
      d_text session.owner;
      d_text session.name;
      d_int session.acknowledged_offset;
      d_text session.chunk_plan;
      d_float session.expires_at;
      d_float session.created_at;
    ]

let get_upload_session c id =
  match
    query c
      ("SELECT " ^ upload_session_columns
     ^ " FROM upload_sessions WHERE id = ?")
      [ d_text id ]
  with
  | [] -> None
  | row :: _ -> Some (upload_session_of_row row)

let update_upload_session_offset c ~id ~acknowledged_offset =
  execute c
    "UPDATE upload_sessions SET acknowledged_offset = ? WHERE id = ?"
    [ d_int acknowledged_offset; d_text id ]

let delete_upload_session c id =
  execute c "DELETE FROM upload_sessions WHERE id = ?" [ d_text id ]

let set_object_owner c ~id ~owner =
  execute c "UPDATE objects SET owner = ? WHERE id = ?"
    [ d_text owner; d_text id ];
  Sqlite3.changes c.db > 0

let list_objects_page c ?owner ~limit ~offset () =
  let sql, params =
    match owner with
    | None ->
        ( "SELECT " ^ object_columns
          ^ " FROM objects ORDER BY created_at, id LIMIT ? OFFSET ?",
          [ d_int limit; d_int offset ] )
    | Some owner ->
        ( "SELECT " ^ object_columns
          ^ " FROM objects WHERE owner = ? ORDER BY created_at, id LIMIT ? \
             OFFSET ?",
          [ d_text owner; d_int limit; d_int offset ] )
  in
  query c sql params |> List.map object_of_row

let count_objects c ?owner () =
  let sql, params =
    match owner with
    | None -> ("SELECT COUNT(*) FROM objects", [])
    | Some owner ->
        ("SELECT COUNT(*) FROM objects WHERE owner = ?", [ d_text owner ])
  in
  match query c sql params with [ row ] -> req_int row 0 | _ -> 0

type stats = {
  stat_objects : int;
  stat_chunks : int;
  stat_locations : int;
  stat_object_bytes : int;
  stat_stored_bytes : int;
}

let stats c =
  let scalar sql =
    match query c sql [] with
    | [ row ] -> ( try req_int row 0 with _ -> 0)
    | _ -> 0
  in
  {
    stat_objects = scalar "SELECT COUNT(*) FROM objects";
    stat_chunks = scalar "SELECT COUNT(*) FROM chunks";
    stat_locations = scalar "SELECT COUNT(*) FROM locations";
    stat_object_bytes = scalar "SELECT COALESCE(SUM(size), 0) FROM objects";
    stat_stored_bytes = scalar "SELECT COALESCE(SUM(stored_size), 0) FROM chunks";
  }
