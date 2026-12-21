type location = {
  volume_id : string;
  replica_index : int;
  pack_id : string option;
  frame_offset : int;
  frame_length : int;
  blob_name : string;
}

type chunk = {
  id : string;
  ordinal : int;
  codec : Codec.t;
  sequence : int;
  flags : int;
  plaintext_size : int option;
  stored_size : int option;
  nonce : string option;
  key_ref : string option;
  container_version : int option;
  locations : location list;
}

type object_info = {
  id : string;
  owner : string;
  name : string;
  size : int;
  whole_hash : string;
  codec_summary : string;
  wrapped_key : string;
  created_at : float;
}

type volume = {
  id : string;
  guild_id : string;
  channel_id : string;
  max_file_bytes : int;
}

type t = {
  version : int;
  object_info : object_info;
  chunks : chunk list;
  volume : volume option;
}

let int_field name fields ~default =
  match List.assoc_opt name fields with
  | Some (`Int n) -> n
  | Some (`Intlit s) -> int_of_string_opt s |> Option.value ~default
  | Some (`Float f) -> int_of_float f
  | _ -> default

let float_field name fields ~default =
  match List.assoc_opt name fields with
  | Some (`Float f) -> f
  | Some (`Int n) -> float_of_int n
  | Some (`Intlit s) -> float_of_string_opt s |> Option.value ~default
  | _ -> default

let string_field name fields ~default =
  match List.assoc_opt name fields with
  | Some (`String s) -> s
  | _ -> default

let string_opt_field name fields =
  match List.assoc_opt name fields with
  | Some (`String s) -> Some s
  | _ -> None

let int_opt_field name fields =
  match List.assoc_opt name fields with
  | Some (`Int n) -> Some n
  | Some (`Intlit s) -> int_of_string_opt s
  | Some (`Float f) -> Some (int_of_float f)
  | _ -> None

let location_to_json (loc : location) =
  `Assoc
    [
      ("volume_id", `String loc.volume_id);
      ("replica_index", `Int loc.replica_index);
      ("pack_id", match loc.pack_id with None -> `Null | Some s -> `String s);
      ("frame_offset", `Int loc.frame_offset);
      ("frame_length", `Int loc.frame_length);
      ("blob_name", `String loc.blob_name);
    ]

let location_of_json = function
  | `Assoc fields ->
      Some
        {
          volume_id = string_field "volume_id" fields ~default:"";
          replica_index = int_field "replica_index" fields ~default:0;
          pack_id = string_opt_field "pack_id" fields;
          frame_offset = int_field "frame_offset" fields ~default:0;
          frame_length = int_field "frame_length" fields ~default:0;
          blob_name = string_field "blob_name" fields ~default:"";
        }
  | _ -> None

let chunk_to_json (chunk : chunk) =
  `Assoc
    [
      ("id", `String chunk.id);
      ("ordinal", `Int chunk.ordinal);
      ("codec", `String (String.make 1 (Codec.char_of chunk.codec)));
      ("sequence", `Int chunk.sequence);
      ("flags", `Int chunk.flags);
      ( "plaintext_size",
        match chunk.plaintext_size with None -> `Null | Some n -> `Int n );
      ( "stored_size",
        match chunk.stored_size with None -> `Null | Some n -> `Int n );
      ("nonce", match chunk.nonce with None -> `Null | Some s -> `String s);
      ( "key_ref",
        match chunk.key_ref with None -> `Null | Some s -> `String s );
      ( "container_version",
        match chunk.container_version with
        | None -> `Null
        | Some n -> `Int n );
      ("locations", `List (List.map location_to_json chunk.locations));
    ]

let chunk_of_json = function
  | `Assoc fields -> (
      let codec =
        match string_field "codec" fields ~default:"" with
        | "s" | "stored" -> Some Codec.Stored
        | "z" | "zstd" -> Some Codec.Zstd
        | "" -> (
            match int_opt_field "codec" fields with
            | Some n -> Codec.of_int n
            | None -> None)
        | c when String.length c = 1 -> Codec.of_char c.[0]
        | _ -> None
      in
      match string_opt_field "id" fields with
      | Some id -> (
          match codec with
          | Some codec ->
              let locations =
                match List.assoc_opt "locations" fields with
                | Some (`List items) -> List.filter_map location_of_json items
                | _ -> []
              in
              Some
                {
                  id;
                  ordinal = int_field "ordinal" fields ~default:0;
                  codec;
                  sequence = int_field "sequence" fields ~default:0;
                  flags = int_field "flags" fields ~default:0;
                  plaintext_size = int_opt_field "plaintext_size" fields;
                  stored_size = int_opt_field "stored_size" fields;
                  nonce = string_opt_field "nonce" fields;
                  key_ref = string_opt_field "key_ref" fields;
                  container_version =
                    int_opt_field "container_version" fields;
                  locations;
                }
          | None -> None)
      | None -> None)
  | _ -> None

let to_json (m : t) =
  let obj = m.object_info in
  `Assoc
    [
      ("version", `Int m.version);
      ( "object",
        `Assoc
          [
            ("id", `String obj.id);
            ("owner", `String obj.owner);
            ("name", `String obj.name);
            ("size", `Int obj.size);
            ("whole_hash", `String obj.whole_hash);
            ("codec_summary", `String obj.codec_summary);
            ("wrapped_key", `String obj.wrapped_key);
            ("created_at", `Float obj.created_at);
          ] );
      ("chunks", `List (List.map chunk_to_json m.chunks));
      ( "volume",
        match m.volume with
        | None -> `Null
        | Some v ->
            `Assoc
              [
                ("id", `String v.id);
                ("guild_id", `String v.guild_id);
                ("channel_id", `String v.channel_id);
                ("max_file_bytes", `Int v.max_file_bytes);
              ] );
    ]

let encode m = Yojson.Safe.to_string (to_json m)

let of_json data =
  let json =
    try Ok (Yojson.Safe.from_string data) with exn -> Error (Printexc.to_string exn)
  in
  match json with
  | Error e -> Error e
  | Ok (`Assoc fields) -> (
      let object_fields =
        match List.assoc_opt "object" fields with
        | Some (`Assoc fields) -> Some fields
        | _ -> None
      in
      let chunks =
        match List.assoc_opt "chunks" fields with
        | Some (`List items) -> List.filter_map chunk_of_json items
        | _ -> []
      in
      let volume =
        match List.assoc_opt "volume" fields with
        | Some (`Assoc vf) ->
            Some
              {
                id = string_field "id" vf ~default:"";
                guild_id = string_field "guild_id" vf ~default:"";
                channel_id = string_field "channel_id" vf ~default:"";
                max_file_bytes = int_field "max_file_bytes" vf ~default:0;
              }
        | _ -> None
      in
      match object_fields with
      | None -> Error "manifest object is missing"
      | Some obj -> (
          match string_opt_field "id" obj with
          | None -> Error "manifest object id is missing"
          | Some id ->
              Ok
                {
                  version = int_field "version" fields ~default:1;
                  object_info =
                    {
                      id;
                      owner = string_field "owner" obj ~default:"local";
                      name = string_field "name" obj ~default:"";
                      size = int_field "size" obj ~default:0;
                      whole_hash = string_field "whole_hash" obj ~default:"";
                      codec_summary =
                        string_field "codec_summary" obj ~default:"none";
                      wrapped_key =
                        string_field "wrapped_key" obj ~default:"";
                      created_at =
                        float_field "created_at" obj ~default:0.0;
                    };
                  chunks;
                  volume;
                }))
  | Ok _ -> Error "manifest must be a JSON object"
