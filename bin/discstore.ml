open Discstore

let usage () =
  prerr_endline
    "usage: discstore [--config FILE] <command>\n\
     commands:\n\
    \  put <path> [--name NAME]\n\
    \  get <object-id> [output-path]\n\
    \  ls\n\
    \  stat <object-id>\n\
    \  rm <object-id>\n\
    \  volume add [volume-id] [--guild ID] [--channel ID] [--max-file-bytes N]\n\
    \  fsck\n\
    \  scrub\n\
    \  gc [--grace SECONDS]";
  exit 2

let split_config args =
  let rec loop config acc = function
    | "--config" :: path :: rest -> loop (Some path) acc rest
    | "--config=" :: rest -> loop config acc rest
    | arg :: rest when String.length arg > 9 && String.sub arg 0 9 = "--config="
      ->
        loop (Some (String.sub arg 9 (String.length arg - 9))) acc rest
    | arg :: rest -> loop config (arg :: acc) rest
    | [] -> (config, List.rev acc)
  in
  loop None [] args

let parse_options options args =
  let rec loop opts positional = function
    | arg :: value :: rest when List.mem arg options ->
        loop ((arg, value) :: opts) positional rest
    | arg :: rest when List.mem arg options ->
        prerr_endline ("missing value for " ^ arg);
        exit 2
    | arg :: rest -> loop opts (arg :: positional) rest
    | [] -> (opts, List.rev positional)
  in
  loop [] [] args

let option opts name default =
  match List.assoc_opt name opts with Some value -> value | None -> default

let int_option opts name =
  match List.assoc_opt name opts with
  | None -> None
  | Some s -> (
      match int_of_string_opt s with
      | Some n -> Some n
      | None ->
          prerr_endline ("error: invalid " ^ name ^ " value: " ^ s);
          exit 2)

let float_option opts name =
  match List.assoc_opt name opts with
  | None -> None
  | Some s -> (
      match float_of_string_opt s with
      | Some f -> Some f
      | None ->
          prerr_endline ("error: invalid " ^ name ^ " value: " ^ s);
          exit 2)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let write_file path data =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc data)

let with_store config f =
  let store = Store.Local.create config in
  Fun.protect ~finally:(fun () -> Store.Local.close store) (fun () -> f store)

let json_of_object (obj : Catalog.object_info) =
  `Assoc
    [
      ("id", `String obj.id);
      ("name", `String obj.name);
      ("size", `Int obj.size);
      ("whole_hash", `String obj.whole_hash);
      ("codec_summary", `String obj.codec_summary);
      ("state", `String obj.state);
      ("created_at", `Float obj.created_at);
      ( "preview_ref",
        match obj.preview_ref with None -> `Null | Some s -> `String s );
    ]

let json_of_chunk (chunk : Catalog.chunk) =
  `Assoc
    [
      ("id", `String chunk.id);
      ("plaintext_size", `Int chunk.plaintext_size);
      ("stored_size", `Int chunk.stored_size);
      ("codec", `String (Codec.to_string chunk.codec));
      ("flags", `Int chunk.flags);
      ("container_version", `Int chunk.container_version);
    ]

let json_of_location (loc : Catalog.location) =
  `Assoc
    [
      ("volume_id", `String loc.volume_id);
      ("attachment_id", `String loc.attachment_id);
      ("blob_name", `String loc.blob_name);
      ("state", `String loc.state);
      ("pack_id", match loc.pack_id with None -> `Null | Some s -> `String s);
      ("frame_offset", `Int loc.frame_offset);
      ("frame_length", `Int loc.frame_length);
    ]

let cmd_put store args =
  let opts, positional = parse_options [ "--name" ] args in
  match positional with
  | [ path ] ->
      let data = read_file path in
      let name = option opts "--name" (Filename.basename path) in
      let obj = Store.Local.put store ~name data in
      print_endline obj.id
  | _ -> usage ()

let cmd_get store args =
  let _opts, positional = parse_options [] args in
  match positional with
  | [ id ] ->
      let data = Store.Local.get store id in
      output_string stdout data;
      flush stdout
  | [ id; path ] ->
      let data = Store.Local.get store id in
      write_file path data
  | _ -> usage ()

let cmd_ls store args =
  match parse_options [] args with
  | _, [] ->
      Store.Local.list store
      |> List.iter (fun (obj : Catalog.object_info) ->
          Printf.printf "%s\t%s\t%d\t%s\n" obj.id obj.name obj.size
            obj.codec_summary)
  | _ -> usage ()

let cmd_stat store args =
  match parse_options [] args with
  | _, [ id ] ->
      let obj, chunks = Store.Local.stat store id in
      let json =
        `Assoc
          [
            ("object", json_of_object obj);
            ( "chunks",
              `List
                (List.map
                   (fun (chunk : Catalog.chunk) ->
                     `Assoc
                       [
                         ("chunk", json_of_chunk chunk);
                         ( "locations",
                           `List
                             (List.map json_of_location
                                (Catalog.get_locations
                                   (Store.Local.catalog store)
                                   chunk.id)) );
                       ])
                   chunks) );
          ]
      in
      print_endline (Yojson.Basic.pretty_to_string json)
  | _ -> usage ()

let cmd_rm store args =
  match parse_options [] args with
  | _, [ id ] ->
      Store.Local.remove store id;
      print_endline id
  | _ -> usage ()

let cmd_volume store args =
  match args with
  | "add" :: rest ->
      let opts, positional =
        parse_options [ "--guild"; "--channel"; "--max-file-bytes" ] rest
      in
      let id = match positional with [ id ] -> Some id | _ -> None in
      let guild_id = option opts "--guild" "" in
      let channel_id = option opts "--channel" "" in
      let max_file_bytes = int_option opts "--max-file-bytes" in
      let volume =
        Store.Local.volume_add store ?id ~guild_id ~channel_id ?max_file_bytes
          ()
      in
      print_endline volume.id
  | _ -> usage ()

let cmd_fsck store args =
  match parse_options [] args with
  | _, [] ->
      let report = Store.Local.fsck store in
      if report.ok then
        Printf.printf
          "clean (objects=%d chunks=%d locations=%d intents=%d packs=%d)\n"
          report.objects report.chunks report.locations report.intents
          report.packs
      else begin
        print_endline "errors:";
        List.iter (fun e -> print_endline ("  " ^ e)) report.errors;
        exit 1
      end
  | _ -> usage ()

let cmd_scrub store args =
  match parse_options [] args with
  | _, [] ->
      let report = Store.Local.scrub store in
      Printf.printf "scrub: checked %d chunks, %d locations, %d failures\n"
        report.checked_chunks report.checked_locations
        (List.length report.failures);
      List.iter
        (fun (id, msg) -> Printf.printf "  %s: %s\n" id msg)
        report.failures;
      if report.failures <> [] then exit 1
  | _ -> usage ()

let cmd_gc store args =
  match parse_options [ "--grace"; "--now" ] args with
  | opts, [] ->
      let grace = float_option opts "--grace" in
      let now = float_option opts "--now" in
      let report = Store.Local.gc ?now ?grace store in
      Printf.printf
        "gc: removed %d chunks, %d locations, %d intents, %d blobs, %d packs\n"
        report.chunks_removed report.locations_removed report.intents_removed
        report.blobs_removed report.packs_removed
  | _ -> usage ()

let () =
  try
    let config_path, args = split_config (Array.to_list Sys.argv |> List.tl) in
    let config_path =
      match config_path with
      | Some path -> path
      | None -> (
          match Sys.getenv_opt "DISCSTORE_CONFIG" with
          | Some path -> path
          | None -> "discstore.json")
    in
    if args = [] then usage ();
    let config = Config.load config_path in
    match args with
    | "put" :: rest -> with_store config (fun store -> cmd_put store rest)
    | "get" :: rest -> with_store config (fun store -> cmd_get store rest)
    | "ls" :: rest -> with_store config (fun store -> cmd_ls store rest)
    | "stat" :: rest -> with_store config (fun store -> cmd_stat store rest)
    | "rm" :: rest -> with_store config (fun store -> cmd_rm store rest)
    | "volume" :: rest -> with_store config (fun store -> cmd_volume store rest)
    | "fsck" :: rest -> with_store config (fun store -> cmd_fsck store rest)
    | "scrub" :: rest -> with_store config (fun store -> cmd_scrub store rest)
    | "gc" :: rest -> with_store config (fun store -> cmd_gc store rest)
    | _ -> usage ()
  with
  | Config.Error msg | Store.Error msg | Catalog.Error msg ->
      prerr_endline ("error: " ^ msg);
      exit 1
  | Sys_error msg ->
      prerr_endline ("error: " ^ msg);
      exit 1
