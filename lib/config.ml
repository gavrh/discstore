exception Error of string

type t = {
  data_dir : string;
  catalog_path : string;
  blob_dir : string;
  default_max_file_bytes : int;
  zstd_level : int;
  pack_enabled : bool;
  pack_max_objects : int;
  pack_max_bytes : int;
  pack_max_object_bytes : int;
  gc_grace_seconds : float;
  master_key : string;
  backend : string;
  discord_batch_size : int;
  discord_url_refresh_margin : float;
  discord_timeout : float;
  discord_endpoint : string option;
  discord_channels : string list;
  discord_guild_id : string;
  listen_address : string;
  listen_port : int;
  session_ttl_seconds : float;
  cookie_secure : bool;
  bootstrap_admin : string option;
  thumbnails_enabled : bool;
  thumbnail_max_source_bytes : int;
  maintenance_scrub_interval : float;
  maintenance_scrub_checksum : bool;
  maintenance_repair : bool;
  maintenance_gc_interval : float;
  maintenance_thumbs_interval : float;
  maintenance_thumbs_limit : int;
  replication_enabled : bool;
  replica_channel_id : string option;
  replica_guild_id : string option;
}

let master_key_env = "DISCSTORE_MASTER_KEY"
let default_max_file_bytes = 20 * 1024 * 1024
let default_pack_max_objects = 64
let default_pack_max_bytes = 4 * 1024 * 1024
let default_pack_max_object_bytes = 1024 * 1024
let default_gc_grace_seconds = 3600.0
let default_backend = "local"
let default_discord_batch_size = 10
let default_discord_url_refresh_margin = 300.0
let default_discord_timeout = 30.0
let default_listen_address = "127.0.0.1"
let default_listen_port = 8080
let default_session_ttl_seconds = 7.0 *. 86400.0
let default_thumbnail_max_source_bytes = 64 * 1024 * 1024
let default_maintenance_thumbs_limit = 100
let admin_password_env = "DISCSTORE_ADMIN_PASSWORD"

let default ?(data_dir = "") ?(master_key = "") () =
  {
    data_dir;
    catalog_path = Filename.concat data_dir "catalog.sqlite";
    blob_dir = Filename.concat data_dir "blobs";
    default_max_file_bytes;
    zstd_level = 3;
    pack_enabled = true;
    pack_max_objects = default_pack_max_objects;
    pack_max_bytes = default_pack_max_bytes;
    pack_max_object_bytes = default_pack_max_object_bytes;
    gc_grace_seconds = default_gc_grace_seconds;
    master_key;
    backend = default_backend;
    discord_batch_size = default_discord_batch_size;
    discord_url_refresh_margin = default_discord_url_refresh_margin;
    discord_timeout = default_discord_timeout;
    discord_endpoint = None;
    discord_channels = [];
    discord_guild_id = "";
    listen_address = default_listen_address;
    listen_port = default_listen_port;
    session_ttl_seconds = default_session_ttl_seconds;
    cookie_secure = false;
    bootstrap_admin = None;
    thumbnails_enabled = true;
    thumbnail_max_source_bytes = default_thumbnail_max_source_bytes;
    maintenance_scrub_interval = 0.0;
    maintenance_scrub_checksum = false;
    maintenance_repair = false;
    maintenance_gc_interval = 0.0;
    maintenance_thumbs_interval = 0.0;
    maintenance_thumbs_limit = default_maintenance_thumbs_limit;
    replication_enabled = false;
    replica_channel_id = None;
    replica_guild_id = None;
  }

let replica_channels config =
  match config.replica_channel_id with
  | Some channel_id -> [ channel_id ]
  | None -> config.discord_channels

let replica_guild_id config =
  match config.replica_guild_id with
  | Some guild_id -> guild_id
  | None -> config.discord_guild_id

let int_member name json default =
  match Yojson.Basic.Util.member name json with
  | `Null -> default
  | `Int n -> n
  | _ ->
      raise (Error (Printf.sprintf "config field %s must be an integer" name))

let float_member name json default =
  match Yojson.Basic.Util.member name json with
  | `Null -> default
  | `Float f -> f
  | `Int n -> float_of_int n
  | _ -> raise (Error (Printf.sprintf "config field %s must be a number" name))

let bool_member name json default =
  match Yojson.Basic.Util.member name json with
  | `Null -> default
  | `Bool b -> b
  | _ -> raise (Error (Printf.sprintf "config field %s must be a boolean" name))

let string_member_opt name json =
  match Yojson.Basic.Util.member name json with
  | `Null -> None
  | `String s -> Some s
  | _ -> raise (Error (Printf.sprintf "config field %s must be a string" name))

let string_list_member name json =
  match Yojson.Basic.Util.member name json with
  | `Null -> []
  | `List items ->
      List.map
        (function
          | `String s when s <> "" -> s
          | _ ->
              raise
                (Error
                   (Printf.sprintf
                      "config field %s must be a list of non-empty strings"
                      name)))
        items
  | _ ->
      raise
        (Error
           (Printf.sprintf "config field %s must be a list of strings" name))

let interval_member name json =
  let value = float_member name json 0.0 in
  if value < 0.0 then
    raise
      (Error (Printf.sprintf "config field %s must be non-negative" name));
  value

let load path =
  let json =
    try Yojson.Basic.from_file path
    with exn ->
      raise (Error ("cannot read config: " ^ Printexc.to_string exn))
  in
  if json = `Null then raise (Error "config is empty");
  let data_dir =
    match string_member_opt "data_dir" json with
    | Some s -> s
    | None -> raise (Error "config field data_dir is required")
  in
  let catalog_path =
    match string_member_opt "catalog_path" json with
    | Some s -> s
    | None -> Filename.concat data_dir "catalog.sqlite"
  in
  let blob_dir =
    match string_member_opt "blob_dir" json with
    | Some s -> s
    | None -> Filename.concat data_dir "blobs"
  in
  let master_key =
    match Sys.getenv_opt master_key_env with
    | Some key when String.trim key <> "" -> String.trim key
    | _ ->
        raise
          (Error ("environment variable " ^ master_key_env ^ " is required"))
  in
  {
    data_dir;
    catalog_path;
    blob_dir;
    default_max_file_bytes =
      (match Yojson.Basic.Util.member "max_file_bytes" json with
      | `Null -> int_member "default_max_file_bytes" json default_max_file_bytes
      | _ -> int_member "max_file_bytes" json default_max_file_bytes);
    zstd_level = int_member "zstd_level" json 3;
    pack_enabled = bool_member "pack_enabled" json true;
    pack_max_objects =
      int_member "pack_max_objects" json default_pack_max_objects;
    pack_max_bytes = int_member "pack_max_bytes" json default_pack_max_bytes;
    pack_max_object_bytes =
      int_member "pack_max_object_bytes" json default_pack_max_object_bytes;
    gc_grace_seconds =
      float_member "gc_grace_seconds" json default_gc_grace_seconds;
    master_key;
    backend =
      (match string_member_opt "backend" json with
      | None -> default_backend
      | Some backend when backend = "local" || backend = "discord" ->
          backend
      | Some _ ->
          raise
            (Error "config field backend must be \"local\" or \"discord\""));
    discord_batch_size =
      (let value =
         int_member "discord_batch_size" json default_discord_batch_size
       in
       if value < 1 || value > 10 then
         raise
           (Error
              "config field discord_batch_size must be between 1 and 10");
       value);
    discord_url_refresh_margin =
      (let value =
         float_member "discord_url_refresh_margin" json
           default_discord_url_refresh_margin
       in
       if value < 0.0 then
         raise
           (Error
              "config field discord_url_refresh_margin must be \
               non-negative");
       value);
    discord_timeout =
      (let value =
         float_member "discord_timeout" json default_discord_timeout
       in
       if value <= 0.0 then
         raise (Error "config field discord_timeout must be positive");
       value);
    discord_endpoint = string_member_opt "discord_endpoint" json;
    discord_channels = string_list_member "discord_channels" json;
    discord_guild_id =
      (match string_member_opt "discord_guild_id" json with
      | Some s -> s
      | None -> "");
    listen_address =
      (match string_member_opt "listen_address" json with
      | Some s -> s
      | None -> default_listen_address);
    listen_port = int_member "listen_port" json default_listen_port;
    session_ttl_seconds =
      float_member "session_ttl_seconds" json default_session_ttl_seconds;
    cookie_secure = bool_member "cookie_secure" json false;
    bootstrap_admin = string_member_opt "bootstrap_admin" json;
    thumbnails_enabled = bool_member "thumbnails_enabled" json true;
    thumbnail_max_source_bytes =
      (let value =
         int_member "thumbnail_max_source_bytes" json
           default_thumbnail_max_source_bytes
       in
       if value < 0 then
         raise
           (Error
              "config field thumbnail_max_source_bytes must be non-negative");
       value);
    maintenance_scrub_interval =
      interval_member "maintenance_scrub_interval" json;
    maintenance_scrub_checksum =
      bool_member "maintenance_scrub_checksum" json false;
    maintenance_repair = bool_member "maintenance_repair" json false;
    maintenance_gc_interval = interval_member "maintenance_gc_interval" json;
    maintenance_thumbs_interval =
      interval_member "maintenance_thumbs_interval" json;
    maintenance_thumbs_limit =
      (let value =
         int_member "maintenance_thumbs_limit" json
           default_maintenance_thumbs_limit
       in
       if value < 0 then
         raise
           (Error "config field maintenance_thumbs_limit must be non-negative");
       value);
    replication_enabled = bool_member "replication_enabled" json false;
    replica_channel_id = string_member_opt "replica_channel_id" json;
    replica_guild_id = string_member_opt "replica_guild_id" json;
  }
  |> fun config ->
  if
    config.replication_enabled
    && List.for_all (fun channel -> channel = "") (replica_channels config)
  then
    raise
      (Error
         "replication_enabled requires replica_channel_id or discord_channels");
  config
