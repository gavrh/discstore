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
    \  quarantine clear [--name NAME]\n\
    \  volume add [volume-id] [--guild ID] [--channel ID] [--max-file-bytes N]\n\
    \  volume ls\n\
    \  usage\n\
    \  fsck\n\
    \  scrub [--checksum]\n\
    \  repair\n\
    \  rebuild [--channel ID]...\n\
    \  gc [--grace SECONDS]\n\
    \  thumbs [--limit N]\n\
    \  maintain [--all | --task scrub|gc|thumbs]...";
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

let all_options opts name =
  List.filter_map
    (fun (key, value) -> if key = name then Some value else None)
    opts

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

let with_store ~sw ~net ~clock config f =
  let store = Discstore_discord.Backend_factory.create ~sw ~net ~clock config in
  Fun.protect ~finally:(fun () -> Backend.close store) (fun () -> f store)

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
      let obj = Backend.put store ~name data in
      print_endline obj.id
  | _ -> usage ()

let cmd_get store args =
  let _opts, positional = parse_options [] args in
  match positional with
  | [ id ] ->
      let data = Backend.get store id in
      output_string stdout data;
      flush stdout
  | [ id; path ] ->
      let data = Backend.get store id in
      write_file path data
  | _ -> usage ()

let cmd_ls store args =
  match parse_options [] args with
  | _, [] ->
      Backend.list store
      |> List.iter (fun (obj : Catalog.object_info) ->
          Printf.printf "%s\t%s\t%d\t%s\n" obj.id obj.name obj.size
            obj.codec_summary)
  | _ -> usage ()

let cmd_stat store args =
  match parse_options [] args with
  | _, [ id ] ->
      let obj, chunks = Backend.stat store id in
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
                                (Catalog.get_locations (Backend.catalog store)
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
      Backend.remove store id;
      print_endline id
  | _ -> usage ()

let cmd_quarantine store args =
  match parse_options [ "--name" ] args with
  | opts, [ "clear" ] ->
      let name = List.assoc_opt "--name" opts in
      let cache =
        Discstore_discord.Url_cache.create (Some (Backend.catalog store))
      in
      let cleared =
        Discstore_discord.Url_cache.clear_quarantine cache ?name ()
      in
      Printf.printf "quarantine: cleared %d\n" cleared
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
        Backend.volume_add store ?id ~guild_id ~channel_id ?max_file_bytes ()
      in
      print_endline volume.id
  | [] | [ "ls" ] ->
      print_endline "volume\tguild\tchannel\tmax_file_bytes\tused_bytes\thealth";
      Backend.volumes store
      |> List.iter (fun (volume : Catalog.volume) ->
          Printf.printf "%s\t%s\t%s\t%d\t%d\t%s\n" volume.id
            (Usage.display_id volume.guild_id)
            (Usage.display_id volume.channel_id)
            volume.max_file_bytes volume.used_bytes volume.health)
  | _ -> usage ()

let cmd_usage store args =
  match parse_options [] args with
  | _, [] ->
      print_string (Usage.to_text (Usage.compute (Backend.catalog store)))
  | _ -> usage ()

let cmd_maintain store args =
  let all = List.mem "--all" args in
  let args = List.filter (fun arg -> arg <> "--all") args in
  match parse_options [ "--task" ] args with
  | opts, [] -> (
      let named =
        all_options opts "--task"
        |> List.map (fun name ->
            match Maintenance.task_of_string name with
            | Some task -> task
            | None ->
                prerr_endline ("error: unknown task: " ^ name);
                exit 2)
      in
      let tasks =
        if all then Some Maintenance.all_tasks
        else if named <> [] then Some named
        else None
      in
      let config = Backend.config store in
      match Maintenance.run ?tasks config store with
      | None ->
          print_endline "maintain: skipped (another run in progress)";
          exit 1
      | Some [] -> print_endline "maintain: nothing due"
      | Some results ->
          List.iter
            (fun (result : Maintenance.result) ->
              let detail =
                match result.outcome with
                | Maintenance.Failed_run reason | Maintenance.Skipped_run reason
                  ->
                    "\t" ^ reason
                | Maintenance.Ok_run -> ""
              in
              Printf.printf "%s\t%s\t%.1fms%s\n"
                (Maintenance.task_name result.task)
                (Maintenance.outcome_label result.outcome)
                (result.duration *. 1000.0)
                detail)
            results;
          if
            List.exists
              (fun (result : Maintenance.result) ->
                match result.outcome with
                | Maintenance.Failed_run _ -> true
                | _ -> false)
              results
          then exit 1)
  | _ -> usage ()

let cmd_fsck store args =
  match parse_options [] args with
  | _, [] ->
      let report = Backend.fsck store in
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
  let checksum = List.mem "--checksum" args in
  let args = List.filter (fun arg -> arg <> "--checksum") args in
  match parse_options [] args with
  | _, [] ->
      let report = Backend.scrub ~checksum store in
      Printf.printf "scrub: checked %d chunks, %d locations, %d failures\n"
        report.checked_chunks report.checked_locations
        (List.length report.failures);
      List.iter
        (fun (id, msg) -> Printf.printf "  %s: %s\n" id msg)
        report.failures;
      if report.failures <> [] then exit 1
  | _ -> usage ()

let cmd_repair store args =
  match parse_options [] args with
  | _, [] ->
      let report = Backend.repair store in
      Printf.printf "repair: repaired %d locations, %d unrecoverable\n"
        (List.length report.repaired)
        (List.length report.unrecoverable);
      List.iter
        (fun (id, replica) ->
          Printf.printf "  repaired %s (replica %d)\n" id replica)
        report.repaired;
      List.iter
        (fun (id, msg) -> Printf.printf "  unrecoverable %s: %s\n" id msg)
        report.unrecoverable;
      if report.unrecoverable <> [] then exit 1
  | _ -> usage ()

let cmd_rebuild store args =
  match parse_options [ "--channel" ] args with
  | opts, [] ->
      let channels = all_options opts "--channel" in
      let report =
        Backend.rebuild ~channels:(if channels = [] then [] else channels) store
      in
      Printf.printf
        "rebuild: channels=%d messages=%d objects=%d chunks=%d locations=%d \
         packs=%d manifests=%d errors=%d\n"
        report.channels_scanned report.messages_scanned report.objects
        report.chunks report.locations report.packs report.manifests
        (List.length report.errors);
      List.iter (fun e -> Printf.printf "  error: %s\n" e) report.errors;
      if report.errors <> [] then exit 1
  | _ -> usage ()

let cmd_gc store args =
  match parse_options [ "--grace"; "--now" ] args with
  | opts, [] ->
      let grace = float_option opts "--grace" in
      let now = float_option opts "--now" in
      let report = Backend.gc ?now ?grace store in
      Printf.printf
        "gc: removed %d chunks, %d locations, %d intents, %d blobs, %d packs, \
         %d messages\n"
        report.chunks_removed report.locations_removed report.intents_removed
        report.blobs_removed report.packs_removed report.messages_removed
  | _ -> usage ()

let cmd_thumbs store args =
  match parse_options [ "--limit" ] args with
  | opts, [] ->
      let limit =
        match int_option opts "--limit" with
        | None -> None
        | Some n when n > 0 -> Some n
        | Some _ ->
            prerr_endline "error: --limit must be positive";
            exit 2
      in
      let config = Backend.config store in
      if not config.Config.thumbnails_enabled then
        print_endline "thumbnails disabled"
      else
        let report = Preview.run ?limit config store in
        List.iter
          (fun (entry : Preview.entry) ->
            let result =
              match entry.outcome with
              | Preview.Generated _ -> "generated"
              | Preview.Skipped reason -> "skipped: " ^ reason
              | Preview.Failed reason -> "failed: " ^ reason
            in
            Printf.printf "%s\t%s\t%s\n" entry.id entry.name result)
          report.entries;
        Printf.printf "thumbs: %d generated, %d skipped, %d failed\n"
          report.generated report.skipped report.failed;
        if report.failed > 0 then exit 1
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
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let net = Eio.Stdenv.net env in
    let clock = Eio.Stdenv.clock env in
    let run f = with_store ~sw ~net ~clock config f in
    match args with
    | "put" :: rest -> run (fun store -> cmd_put store rest)
    | "get" :: rest -> run (fun store -> cmd_get store rest)
    | "ls" :: rest -> run (fun store -> cmd_ls store rest)
    | "stat" :: rest -> run (fun store -> cmd_stat store rest)
    | "rm" :: rest -> run (fun store -> cmd_rm store rest)
    | "quarantine" :: rest -> run (fun store -> cmd_quarantine store rest)
    | "volume" :: rest -> run (fun store -> cmd_volume store rest)
    | "fsck" :: rest -> run (fun store -> cmd_fsck store rest)
    | "scrub" :: rest -> run (fun store -> cmd_scrub store rest)
    | "repair" :: rest -> run (fun store -> cmd_repair store rest)
    | "rebuild" :: rest -> run (fun store -> cmd_rebuild store rest)
    | "gc" :: rest -> run (fun store -> cmd_gc store rest)
    | "thumbs" :: rest -> run (fun store -> cmd_thumbs store rest)
    | "usage" :: rest -> run (fun store -> cmd_usage store rest)
    | "maintain" :: rest -> run (fun store -> cmd_maintain store rest)
    | _ -> usage ()
  with
  | Config.Error msg | Store.Error msg | Catalog.Error msg ->
      prerr_endline ("error: " ^ msg);
      exit 1
  | Sys_error msg ->
      prerr_endline ("error: " ^ msg);
      exit 1
