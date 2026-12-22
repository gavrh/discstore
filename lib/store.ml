exception Error of string

type gc_report = {
  chunks_removed : int;
  locations_removed : int;
  intents_removed : int;
  blobs_removed : int;
  packs_removed : int;
  messages_removed : int;
}

type fsck_report = {
  ok : bool;
  errors : string list;
  objects : int;
  chunks : int;
  locations : int;
  intents : int;
  packs : int;
}

type scrub_report = {
  checked_chunks : int;
  checked_locations : int;
  failures : (string * string) list;
}

type repair_report = {
  repaired : (string * int) list;
  unrecoverable : (string * string) list;
}

type rebuild_report = {
  channels_scanned : int;
  messages_scanned : int;
  objects : int;
  chunks : int;
  locations : int;
  packs : int;
  manifests : int;
  errors : string list;
}

let rec mkdir_p path =
  if path = "" || path = "." || path = "/" then ()
  else if Sys.file_exists path then ()
  else begin
    mkdir_p (Filename.dirname path);
    try Sys.mkdir path 0o700 with Sys_error _ -> ()
  end

let codec_summary codecs =
  let has_stored = List.exists (fun c -> c = Codec.Stored) codecs in
  let has_zstd = List.exists (fun c -> c = Codec.Zstd) codecs in
  match (has_stored, has_zstd) with
  | false, false -> "none"
  | true, false -> "stored"
  | false, true -> "zstd"
  | true, true -> "mixed"

let pack_codec_char codecs =
  match codec_summary codecs with "stored" -> "s" | "zstd" -> "z" | _ -> "m"

type replica = {
  replica_channels : string list;
  replica_guild_id : string;
  replica_put :
    channel_id:string -> name:string -> data:string -> (string, string) result;
}

let replica_index = 1

module Make (B : Blob_store.S) = struct
  type t = {
    config : Config.t;
    catalog : Catalog.t;
    blob : B.t;
    master_key : string;
    remote : Remote.ops option;
    replica : replica option;
  }

  let create_with ?remote ?replica (config : Config.t) blob =
    let master_key =
      match Crypto.parse_master_key config.master_key with
      | Result.Ok _ -> String.trim config.master_key
      | Result.Error e -> raise (Error e)
    in
    mkdir_p (Filename.dirname config.catalog_path);
    mkdir_p config.blob_dir;
    let catalog = Catalog.open_ config.catalog_path in
    { config; catalog; blob; master_key; remote; replica }

  let create (config : Config.t) =
    let blob = B.create config.blob_dir in
    create_with config blob

  let close t = Catalog.close t.catalog
  let catalog t = t.catalog
  let backend t = t.blob
  let config t = t.config
  let remote t = t.remote

  type scanned_attachment = {
    name : Naming.t;
    attachment : Remote.attachment;
    message : Remote.message;
    location : Remote.location;
  }

  type scanned_manifest = {
    manifest : Manifest.t;
    manifest_attachment : Remote.attachment;
    manifest_message : Remote.message;
    manifest_location : Remote.location;
  }

  let volume_add t ?(guild_id = "") ?(channel_id = "")
      ?(max_file_bytes = t.config.default_max_file_bytes) ?id () =
    let id =
      match id with Some id -> id | None -> "vol-" ^ Crypto.random_id ()
    in
    match Catalog.get_volume t.catalog id with
    | Some _ -> raise (Error ("volume already exists: " ^ id))
    | None -> (
        try
          let volume =
            Catalog.add_volume t.catalog ~id ~guild_id ~channel_id
              ~max_file_bytes
          in
          volume
        with Catalog.Error e -> raise (Error e))

  let volumes t = Catalog.list_volumes t.catalog

  let chunk_summary_of_chunks chunks =
    codec_summary (List.map (fun (c : Catalog.chunk) -> c.codec) chunks)

  let new_intent ~object_id ~chunk_ids ~kind ~blob_names =
    {
      Catalog.id = Crypto.random_id ();
      object_id;
      chunk_ids;
      started_at = Catalog.now ();
      kind;
      blob_names;
    }

  let filename_codec codec = String.make 1 (Codec.char_of codec)

  let replica_target t ~(primary : Catalog.volume) =
    match t.replica with
    | None -> None
    | Some replica -> (
        match
          List.find_opt
            (fun channel_id ->
              channel_id <> "" && channel_id <> primary.channel_id)
            replica.replica_channels
        with
        | None -> None
        | Some channel_id ->
            let volume =
              match Catalog.get_volume_by_channel t.catalog channel_id with
              | Some volume -> volume
              | None ->
                  Catalog.add_volume t.catalog
                    ~id:("vol-" ^ Crypto.random_id ())
                    ~guild_id:replica.replica_guild_id ~channel_id
                    ~max_file_bytes:primary.max_file_bytes
            in
            if volume.id = primary.id then None else Some (replica, volume))

  let message_id_of_location t location =
    match t.remote with
    | None -> ""
    | Some remote -> (
        match remote.describe_location location with
        | Some loc -> loc.Remote.message_id
        | None -> "")

  let put_replica t ((replica : replica), (volume : Catalog.volume)) ~name ~data
      =
    let result =
      try replica.replica_put ~channel_id:volume.channel_id ~name ~data
      with exn -> Result.Error (Printexc.to_string exn)
    in
    match result with
    | Result.Error e -> Result.Error e
    | Result.Ok location ->
        Result.Ok (location, message_id_of_location t location)

  let replica_location ~(chunk : Catalog.chunk) ~(volume : Catalog.volume)
      ~result ~blob_name ~pack_id ~frame_offset ~frame_length ~now =
    let attachment_id, message_id, state, verified_at =
      match result with
      | Result.Ok (location, message_id) ->
          (location, message_id, "present", Some now)
      | Result.Error _ -> ("", "", "missing", None)
    in
    {
      Catalog.chunk_id = chunk.id;
      volume_id = volume.id;
      channel_id = volume.channel_id;
      message_id;
      attachment_id;
      replica_index;
      verified_at;
      state;
      blob_name;
      pack_id;
      frame_offset;
      frame_length;
    }

  let store_standalone ?(replicate = true) t ~(volume : Catalog.volume)
      ~object_id ~ordinal ~(chunk : Catalog.chunk) ~container ~now =
    let blob_name =
      Naming.encode
        {
          kind = Naming.Chunk;
          hash = chunk.Catalog.id;
          sequence = ordinal;
          codec = filename_codec chunk.codec;
          flags = chunk.flags;
        }
    in
    let intent =
      new_intent ~object_id ~chunk_ids:[ chunk.id ] ~kind:"chunk"
        ~blob_names:[ blob_name ]
    in
    Catalog.insert_intent t.catalog intent;
    let location =
      match B.put t.blob ~name:blob_name ~data:container with
      | Result.Ok location -> location
      | Result.Error e -> raise (Error e)
    in
    let stored_size = String.length container in
    let replica =
      if not replicate then None
      else
        Option.map
          (fun ((_, replica_volume) as target) ->
            ( replica_volume,
              put_replica t target ~name:blob_name ~data:container ))
          (replica_target t ~primary:volume)
    in
    try
      Catalog.with_tx t.catalog (fun () ->
          Catalog.insert_chunk t.catalog chunk;
          Catalog.insert_location t.catalog
            {
              Catalog.chunk_id = chunk.id;
              volume_id = volume.id;
              channel_id = volume.channel_id;
              message_id = "";
              attachment_id = location;
              replica_index = 0;
              verified_at = Some now;
              state = "present";
              blob_name;
              pack_id = None;
              frame_offset = 0;
              frame_length = stored_size;
            };
          Catalog.update_volume_used t.catalog ~id:volume.id ~delta:stored_size;
          (match replica with
          | None -> ()
          | Some (replica_volume, result) -> (
              Catalog.insert_location t.catalog
                (replica_location ~chunk ~volume:replica_volume ~result
                   ~blob_name ~pack_id:None ~frame_offset:0
                   ~frame_length:stored_size ~now);
              match result with
              | Result.Ok _ ->
                  Catalog.update_volume_used t.catalog ~id:replica_volume.id
                    ~delta:stored_size
              | Result.Error _ -> ()));
          Catalog.delete_intent t.catalog intent.id)
    with exn -> (
      match exn with Catalog.Error e -> raise (Error e) | _ -> raise exn)

  let pack_codec_chars t ~pack_id ~new_codec =
    let codecs =
      Catalog.get_pack_members t.catalog pack_id
      |> List.filter_map (fun (m : Catalog.pack_member) ->
          match Catalog.get_chunk t.catalog m.chunk_id with
          | Some (c : Catalog.chunk) -> Some c.codec
          | None -> None)
    in
    codecs @ [ new_codec ]

  let store_in_pack t ~(volume : Catalog.volume) ~object_id
      ~(chunk : Catalog.chunk) ~container ~now =
    let cfg = t.config in
    let frame_length = String.length container in
    let open_pack =
      match Catalog.get_open_pack t.catalog volume.id with
      | Some (p : Catalog.pack)
        when p.member_count >= cfg.pack_max_objects
             || p.member_count > 0
                && p.total_bytes + frame_length > cfg.pack_max_bytes ->
          Catalog.update_pack t.catalog
            { p with sealed = true; updated_at = now };
          None
      | other -> other
    in
    let pack_id, old_pack, old_blob =
      match open_pack with
      | Some p ->
          let old_blob =
            match B.get t.blob ~location:p.blob_location with
            | Result.Ok data -> data
            | Result.Error e -> raise (Error e)
          in
          (p.id, Some p, Some old_blob)
      | None -> (Crypto.random_hex 32, None, None)
    in
    let existing_members =
      match old_pack with
      | None -> []
      | Some _ -> Catalog.get_pack_members t.catalog pack_id
    in
    let next_ordinal =
      List.fold_left
        (fun acc (m : Catalog.pack_member) -> max acc m.ordinal)
        (-1) existing_members
      + 1
    in
    let old_data =
      match old_blob with Some data -> data | None -> Pack.empty_blob ()
    in
    if old_pack <> None && not (Pack.has_valid_header old_data) then
      raise (Error "pack blob is truncated or has an invalid header");
    let new_blob, new_offset, _frame_length =
      Pack.append_frame ~blob:old_data ~frame:container
    in
    let new_count =
      match old_pack with
      | Some (p : Catalog.pack) -> p.member_count + 1
      | None -> 1
    in
    let new_total =
      match old_pack with
      | Some (p : Catalog.pack) -> p.total_bytes + frame_length
      | None -> frame_length
    in
    let sealed =
      new_count >= cfg.pack_max_objects || new_total >= cfg.pack_max_bytes
    in
    let codec_char =
      pack_codec_char (pack_codec_chars t ~pack_id ~new_codec:chunk.codec)
    in
    let new_blob_name =
      Naming.encode
        {
          kind = Naming.Pack;
          hash = pack_id;
          sequence = new_count;
          codec = codec_char;
          flags = 1;
        }
    in
    let intent =
      new_intent ~object_id ~chunk_ids:[ chunk.id ] ~kind:"pack"
        ~blob_names:[ new_blob_name ]
    in
    Catalog.insert_intent t.catalog intent;
    let new_location =
      match B.put t.blob ~name:new_blob_name ~data:new_blob with
      | Result.Ok location -> location
      | Result.Error e -> raise (Error e)
    in
    let old_size =
      match old_pack with Some _ -> String.length old_data | None -> 0
    in
    let delta = String.length new_blob - old_size in
    let replica =
      match replica_target t ~primary:volume with
      | None -> None
      | Some ((_, replica_volume) as target) ->
          let member_replicas =
            List.map
              (fun (member : Catalog.pack_member) ->
                ( member,
                  Catalog.get_locations t.catalog member.chunk_id
                  |> List.find_opt (fun (loc : Catalog.location) ->
                      loc.replica_index = replica_index
                      && loc.pack_id = Some pack_id) ))
              existing_members
          in
          let result =
            put_replica t target ~name:new_blob_name ~data:new_blob
          in
          Some (replica_volume, member_replicas, result)
    in
    (try
       Catalog.with_tx t.catalog (fun () ->
           Catalog.insert_chunk t.catalog chunk;
           (match old_pack with
           | Some p ->
               Catalog.update_pack t.catalog
                 {
                   p with
                   blob_name = new_blob_name;
                   blob_location = new_location;
                   sealed;
                   member_count = new_count;
                   total_bytes = new_total;
                   blob_size = String.length new_blob;
                   updated_at = now;
                 };
               Catalog.update_pack_locations t.catalog ~pack_id
                 ~blob_location:new_location ~blob_name:new_blob_name
           | None ->
               Catalog.insert_pack t.catalog
                 {
                   Catalog.id = pack_id;
                   volume_id = volume.id;
                   blob_name = new_blob_name;
                   blob_location = new_location;
                   sealed;
                   member_count = new_count;
                   total_bytes = new_total;
                   blob_size = String.length new_blob;
                   created_at = now;
                   updated_at = now;
                 });
           Catalog.insert_location t.catalog
             {
               Catalog.chunk_id = chunk.id;
               volume_id = volume.id;
               channel_id = volume.channel_id;
               message_id = "";
               attachment_id = new_location;
               replica_index = 0;
               verified_at = Some now;
               state = "present";
               blob_name = new_blob_name;
               pack_id = Some pack_id;
               frame_offset = new_offset;
               frame_length;
             };
           Catalog.insert_pack_member t.catalog
             {
               Catalog.pack_id;
               chunk_id = chunk.id;
               ordinal = next_ordinal;
               frame_offset = new_offset;
               frame_length;
             };
           Catalog.update_volume_used t.catalog ~id:volume.id ~delta;
           (match replica with
           | None -> ()
           | Some (replica_volume, member_replicas, result) ->
               (match result with
               | Result.Error _ -> ()
               | Result.Ok (location, message_id) ->
                   Catalog.update_pack_replica_locations t.catalog ~pack_id
                     ~replica_index ~volume_id:replica_volume.id
                     ~channel_id:replica_volume.channel_id ~message_id
                     ~blob_location:location ~blob_name:new_blob_name
                     ~verified_at:now;
                   let healed_bytes =
                     List.fold_left
                       (fun total ((member : Catalog.pack_member), existing) ->
                         match (existing : Catalog.location option) with
                         | Some loc when loc.state = "present" -> total
                         | Some _ -> total + member.frame_length
                         | None ->
                             Catalog.insert_location t.catalog
                               {
                                 Catalog.chunk_id = member.chunk_id;
                                 volume_id = replica_volume.id;
                                 channel_id = replica_volume.channel_id;
                                 message_id;
                                 attachment_id = location;
                                 replica_index;
                                 verified_at = Some now;
                                 state = "present";
                                 blob_name = new_blob_name;
                                 pack_id = Some pack_id;
                                 frame_offset = member.frame_offset;
                                 frame_length = member.frame_length;
                               };
                             total + member.frame_length)
                       0 member_replicas
                   in
                   Catalog.update_volume_used t.catalog ~id:replica_volume.id
                     ~delta:(healed_bytes + frame_length));
               Catalog.insert_location t.catalog
                 (replica_location ~chunk ~volume:replica_volume ~result
                    ~blob_name:new_blob_name ~pack_id:(Some pack_id)
                    ~frame_offset:new_offset ~frame_length ~now));
           Catalog.delete_intent t.catalog intent.id)
     with exn -> (
       match exn with Catalog.Error e -> raise (Error e) | _ -> raise exn));
    (match replica with
    | Some (_, member_replicas, Result.Ok (location, _)) ->
        member_replicas
        |> List.filter_map (fun (_, existing) ->
            match (existing : Catalog.location option) with
            | Some loc
              when loc.attachment_id <> "" && loc.attachment_id <> location ->
                Some loc.attachment_id
            | _ -> None)
        |> List.sort_uniq compare
        |> List.iter (fun old_location ->
            ignore (B.delete t.blob ~location:old_location))
    | _ -> ());
    match old_pack with
    | Some p -> ignore (B.delete t.blob ~location:p.blob_location)
    | None -> ()

  let ensure_chunk t ~(volume : Catalog.volume) ~object_id ~file_key
      ~wrapped_file_key ~plaintext ~ordinal ~now =
    let id = Crypto.chunk_id plaintext in
    match Catalog.get_chunk t.catalog id with
    | Some chunk when Catalog.has_present_location t.catalog id -> chunk
    | existing ->
        (match existing with
        | Some _ ->
            Catalog.with_tx t.catalog (fun () ->
                List.iter
                  (fun (loc : Catalog.location) ->
                    if
                      (loc.pack_id = None || loc.replica_index > 0)
                      && not (loc.replica_index > 0 && loc.attachment_id = "")
                    then
                      Catalog.update_volume_used t.catalog ~id:loc.volume_id
                        ~delta:(-loc.frame_length))
                  (Catalog.get_locations t.catalog id);
                let packs =
                  Catalog.packs_for_chunk t.catalog id |> List.sort_uniq compare
                in
                List.iter
                  (fun pid ->
                    Catalog.delete_pack_member t.catalog ~pack_id:pid
                      ~chunk_id:id;
                    match Catalog.get_pack_members t.catalog pid with
                    | [] -> (
                        match Catalog.get_pack t.catalog pid with
                        | Some pack ->
                            Catalog.update_volume_used t.catalog
                              ~id:pack.volume_id ~delta:(-pack.blob_size);
                            Catalog.delete_pack t.catalog pid
                        | None -> ())
                    | members ->
                        Catalog.update_pack_counts t.catalog ~pack_id:pid
                          ~member_count:(List.length members)
                          ~total_bytes:(Catalog.pack_live_bytes t.catalog pid))
                  packs;
                Catalog.delete_locations_for_chunk t.catalog id;
                Catalog.delete_chunk t.catalog id)
        | None -> ());
        let codec = Codec.choose ~level:t.config.zstd_level plaintext in
        let sealed =
          Crypto.seal ~key:file_key ~codec ~flags:0 ~level:t.config.zstd_level
            plaintext
        in
        let chunk : Catalog.chunk =
          {
            Catalog.id;
            plaintext_size = String.length plaintext;
            stored_size = String.length sealed.container;
            codec;
            nonce = sealed.nonce;
            key_ref = wrapped_file_key;
            flags = 0;
            container_version = Crypto.format_version;
            created_at = now;
          }
        in
        let pack_eligible =
          t.config.pack_enabled
          && String.length plaintext <= t.config.pack_max_object_bytes
          && String.length plaintext > 0
        in
        if pack_eligible then
          store_in_pack t ~volume ~object_id ~chunk ~container:sealed.container
            ~now
        else
          store_standalone t ~volume ~object_id ~ordinal ~chunk
            ~container:sealed.container ~now;
        chunk

  let manifest_of_object t ~(volume : Catalog.volume)
      ~(object_info : Catalog.object_info) ~chunks =
    let chunk_entries =
      List.mapi
        (fun ordinal (chunk : Catalog.chunk) ->
          let locations =
            Catalog.get_locations t.catalog chunk.id
            |> List.map (fun (loc : Catalog.location) ->
                {
                  Manifest.volume_id = loc.volume_id;
                  replica_index = loc.replica_index;
                  pack_id = loc.pack_id;
                  frame_offset = loc.frame_offset;
                  frame_length = loc.frame_length;
                  blob_name = loc.blob_name;
                })
          in
          {
            Manifest.id = chunk.id;
            ordinal;
            codec = chunk.codec;
            sequence = ordinal;
            flags = chunk.flags;
            plaintext_size = Some chunk.plaintext_size;
            stored_size = Some chunk.stored_size;
            nonce = Some chunk.nonce;
            key_ref = Some chunk.key_ref;
            container_version = Some chunk.container_version;
            locations;
          })
        chunks
    in
    {
      Manifest.version = 1;
      object_info =
        {
          Manifest.id = object_info.id;
          owner = object_info.owner;
          name = object_info.name;
          size = object_info.size;
          whole_hash = object_info.whole_hash;
          codec_summary = object_info.codec_summary;
          wrapped_key = object_info.wrapped_key;
          created_at = object_info.created_at;
        };
      chunks = chunk_entries;
      volume =
        Some
          {
            Manifest.id = volume.id;
            guild_id = volume.guild_id;
            channel_id = volume.channel_id;
            max_file_bytes = volume.max_file_bytes;
          };
    }

  let preview_chunk_flag = 1

  let put_preview t ~object_id data =
    if data = "" then raise (Error "cannot store empty preview chunk");
    let volume =
      match Catalog.pick_volume t.catalog with
      | Some v -> v
      | None -> raise (Error "no volume configured; run 'volume add' first")
    in
    let id = Crypto.chunk_id data in
    match Catalog.get_chunk t.catalog id with
    | Some chunk when Catalog.has_present_location t.catalog id -> chunk
    | existing ->
        (match existing with
        | Some _ ->
            Catalog.with_tx t.catalog (fun () ->
                List.iter
                  (fun (loc : Catalog.location) ->
                    if
                      (loc.pack_id = None || loc.replica_index > 0)
                      && not (loc.replica_index > 0 && loc.attachment_id = "")
                    then
                      Catalog.update_volume_used t.catalog ~id:loc.volume_id
                        ~delta:(-loc.frame_length))
                  (Catalog.get_locations t.catalog id);
                let packs =
                  Catalog.packs_for_chunk t.catalog id |> List.sort_uniq compare
                in
                List.iter
                  (fun pid ->
                    Catalog.delete_pack_member t.catalog ~pack_id:pid
                      ~chunk_id:id;
                    match Catalog.get_pack_members t.catalog pid with
                    | [] -> (
                        match Catalog.get_pack t.catalog pid with
                        | Some pack ->
                            Catalog.update_volume_used t.catalog
                              ~id:pack.volume_id ~delta:(-pack.blob_size);
                            Catalog.delete_pack t.catalog pid
                        | None -> ())
                    | members ->
                        Catalog.update_pack_counts t.catalog ~pack_id:pid
                          ~member_count:(List.length members)
                          ~total_bytes:(Catalog.pack_live_bytes t.catalog pid))
                  packs;
                Catalog.delete_locations_for_chunk t.catalog id;
                Catalog.delete_chunk t.catalog id)
        | None -> ());
        let now = Catalog.now () in
        let file_key = Crypto.generate_key () in
        let wrapped_file_key =
          Crypto.wrap_key ~master_key:t.master_key ~key:file_key
        in
        let codec = Codec.choose ~level:t.config.zstd_level data in
        let sealed =
          Crypto.seal ~key:file_key ~codec ~flags:preview_chunk_flag
            ~level:t.config.zstd_level data
        in
        let chunk : Catalog.chunk =
          {
            Catalog.id;
            plaintext_size = String.length data;
            stored_size = String.length sealed.container;
            codec;
            nonce = sealed.nonce;
            key_ref = wrapped_file_key;
            flags = preview_chunk_flag;
            container_version = Crypto.format_version;
            created_at = now;
          }
        in
        store_standalone ~replicate:false t ~volume ~object_id ~ordinal:0 ~chunk
          ~container:sealed.container ~now;
        chunk

  let put t ~name data =
    let volume =
      match Catalog.pick_volume t.catalog with
      | Some v -> v
      | None -> raise (Error "no volume configured; run 'volume add' first")
    in
    if String.length data > volume.max_file_bytes then
      raise (Error "object exceeds volume max_file_bytes");
    let now = Catalog.now () in
    let params = Chunker.params_for_max_file_bytes volume.max_file_bytes in
    let pieces = Chunker.chunk ~params data in
    let object_id = Crypto.random_id () in
    let file_key = Crypto.generate_key () in
    let wrapped_file_key =
      Crypto.wrap_key ~master_key:t.master_key ~key:file_key
    in
    let chunks =
      List.mapi
        (fun ordinal plaintext ->
          ensure_chunk t ~volume ~object_id ~file_key ~wrapped_file_key
            ~plaintext ~ordinal ~now)
        pieces
    in
    let summary = chunk_summary_of_chunks chunks in
    let object_info =
      {
        Catalog.id = object_id;
        owner = "local";
        name;
        size = String.length data;
        whole_hash = Crypto.blake2b_256 data;
        codec_summary = summary;
        preview_ref = None;
        state = "committed";
        wrapped_key = wrapped_file_key;
        created_at = now;
      }
    in
    let manifest_pending =
      match t.remote with
      | None -> None
      | Some _ ->
          let manifest = manifest_of_object t ~volume ~object_info ~chunks in
          let manifest_data = Manifest.encode manifest in
          let blob_name =
            Naming.encode
              {
                kind = Naming.Manifest;
                hash = Crypto.blake2b_256 manifest_data;
                sequence = 0;
                codec = "j";
                flags = 0;
              }
          in
          let intent =
            new_intent ~object_id
              ~chunk_ids:(List.map (fun (c : Catalog.chunk) -> c.id) chunks)
              ~kind:"manifest" ~blob_names:[ blob_name ]
          in
          Catalog.insert_intent t.catalog intent;
          let location =
            match B.put t.blob ~name:blob_name ~data:manifest_data with
            | Result.Ok location -> location
            | Result.Error e -> raise (Error e)
          in
          let channel_id, message_id =
            match t.remote with
            | Some remote -> (
                match remote.describe_location location with
                | Some loc -> (loc.Remote.channel_id, loc.message_id)
                | None -> (volume.channel_id, ""))
            | None -> (volume.channel_id, "")
          in
          Some
            ( intent,
              {
                Catalog.object_id;
                volume_id = volume.id;
                channel_id;
                message_id;
                attachment_id = location;
                blob_name;
                created_at = now;
              } )
    in
    (try
       Catalog.with_tx t.catalog (fun () ->
           Catalog.insert_object t.catalog object_info;
           List.iteri
             (fun ordinal (chunk : Catalog.chunk) ->
               Catalog.add_chunk_ref t.catalog ~chunk_id:chunk.id ~object_id
                 ~ordinal)
             chunks;
           match manifest_pending with
           | None -> ()
           | Some (intent, manifest) ->
               Catalog.insert_manifest t.catalog manifest;
               Catalog.delete_intent t.catalog intent.id)
     with exn -> (
       match exn with Catalog.Error e -> raise (Error e) | _ -> raise exn));
    let preview_ref =
      try
        match Thumbnail.encode t.config ~name data with
        | Thumbnail.Encoded preview -> (
            let chunk = put_preview t ~object_id preview in
            try
              Catalog.set_preview_ref t.catalog ~object_id
                ~preview_ref:(Some chunk.id);
              Some chunk.id
            with _ -> None)
        | Thumbnail.Skipped _ | Thumbnail.Failed _ -> None
      with _ -> None
    in
    { object_info with preview_ref }

  let read_at_location t (chunk : Catalog.chunk) (loc : Catalog.location) =
    match B.get t.blob ~location:loc.attachment_id with
    | Result.Error e -> Result.Error e
    | Result.Ok blob -> (
        let blob_len = String.length blob in
        if
          loc.frame_offset < 0 || loc.frame_length < 0
          || loc.frame_offset + loc.frame_length > blob_len
        then Result.Error ("location out of bounds for chunk " ^ chunk.id)
        else
          let container = String.sub blob loc.frame_offset loc.frame_length in
          match Crypto.unwrap_key ~master_key:t.master_key chunk.key_ref with
          | Result.Error e -> Result.Error e
          | Result.Ok key -> (
              match Crypto.unseal ~key container with
              | Result.Error e -> Result.Error e
              | Result.Ok (plaintext, codec, _flags) ->
                  if codec <> chunk.codec then Result.Error "codec mismatch"
                  else if String.length plaintext <> chunk.plaintext_size then
                    Result.Error "plaintext size mismatch"
                  else if Crypto.chunk_id plaintext <> chunk.id then
                    Result.Error "plaintext hash mismatch"
                  else Result.Ok plaintext))

  let read_container t (loc : Catalog.location) =
    match B.get t.blob ~location:loc.attachment_id with
    | Result.Error e -> Result.Error e
    | Result.Ok blob ->
        let blob_len = String.length blob in
        if
          loc.frame_offset < 0 || loc.frame_length < 0
          || loc.frame_offset + loc.frame_length > blob_len
        then Result.Error ("location out of bounds for chunk " ^ loc.chunk_id)
        else Result.Ok (String.sub blob loc.frame_offset loc.frame_length)

  let container_matches t (chunk : Catalog.chunk) container =
    match Crypto.unwrap_key ~master_key:t.master_key chunk.key_ref with
    | Result.Error e -> Result.Error e
    | Result.Ok key -> (
        match Crypto.unseal ~key container with
        | Result.Error e -> Result.Error e
        | Result.Ok (plaintext, codec, _flags) ->
            if codec <> chunk.codec then Result.Error "codec mismatch"
            else if String.length plaintext <> chunk.plaintext_size then
              Result.Error "plaintext size mismatch"
            else if Crypto.chunk_id plaintext <> chunk.id then
              Result.Error "plaintext hash mismatch"
            else Result.Ok ())

  let compare_message_id a b =
    match (Int64.of_string_opt a, Int64.of_string_opt b) with
    | Some x, Some y -> Int64.compare x y
    | _ -> String.compare a b

  let scan_channel remote ~channel_id =
    let rec loop before acc =
      let before_arg = before in
      let after_arg = None in
      match
        remote.Remote.list_messages ~channel_id ~before:before_arg
          ~after:after_arg ~limit:100
      with
      | Result.Error e -> Result.Error e
      | Result.Ok [] -> Result.Ok (List.rev acc)
      | Result.Ok messages ->
          let oldest =
            List.fold_left
              (fun current (message : Remote.message) ->
                if compare_message_id message.message_id current < 0 then
                  message.message_id
                else current)
              (List.hd messages).message_id messages
          in
          let no_progress =
            match before with
            | Some previous -> previous = oldest
            | None -> false
          in
          if no_progress then Result.Ok (List.rev (messages @ acc))
          else if List.length messages < 100 then
            Result.Ok (List.rev (messages @ acc))
          else loop (Some oldest) (messages @ acc)
    in
    loop None []

  let read_chunk t (chunk : Catalog.chunk) =
    let locations = Catalog.get_locations t.catalog chunk.id in
    let present =
      List.filter (fun (l : Catalog.location) -> l.state = "present") locations
    in
    match present with
    | [] -> raise (Error ("no present location for chunk " ^ chunk.id))
    | loc :: _ -> (
        match read_at_location t chunk loc with
        | Result.Ok plaintext -> plaintext
        | Result.Error e -> raise (Error e))

  let get_preview t object_id =
    match Catalog.get_object t.catalog object_id with
    | None -> None
    | Some obj -> (
        match obj.preview_ref with
        | None -> None
        | Some chunk_id -> (
            match Catalog.get_chunk t.catalog chunk_id with
            | None -> None
            | Some chunk -> ( try Some (read_chunk t chunk) with _ -> None)))

  let get t id =
    let obj =
      match Catalog.get_object t.catalog id with
      | Some obj -> obj
      | None -> raise (Error ("object not found: " ^ id))
    in
    let chunks = Catalog.object_chunks t.catalog id in
    let buffer = Buffer.create obj.size in
    List.iter
      (fun (chunk : Catalog.chunk) ->
        let plaintext = read_chunk t chunk in
        Buffer.add_string buffer plaintext)
      chunks;
    let data = Buffer.contents buffer in
    if String.length data <> obj.size then
      raise (Error ("object size mismatch for " ^ id));
    if Crypto.blake2b_256 data <> obj.whole_hash then
      raise (Error ("object hash mismatch for " ^ id));
    data

  let range_slices t id ~offset ~length =
    let obj =
      match Catalog.get_object t.catalog id with
      | Some obj -> obj
      | None -> raise (Error ("object not found: " ^ id))
    in
    if offset < 0 || length < 0 then raise (Error "invalid range");
    if offset > obj.size || length > obj.size - offset then
      raise (Error ("range out of bounds for " ^ id));
    let chunks = Catalog.object_chunks t.catalog id in
    let total = ref 0 in
    let stop = offset + length in
    let slices =
      List.filter_map
        (fun (chunk : Catalog.chunk) ->
          let chunk_start = !total in
          let chunk_end = chunk_start + chunk.plaintext_size in
          total := chunk_end;
          if chunk.plaintext_size <= 0 then None
          else if chunk_end <= offset || chunk_start >= stop then None
          else
            let from = max offset chunk_start - chunk_start in
            let last = min stop chunk_end - chunk_start in
            if last <= from then None else Some (chunk, from, last - from))
        chunks
    in
    if !total <> obj.size then raise (Error ("object size mismatch for " ^ id));
    List.to_seq slices
    |> Seq.map (fun (chunk, from, slice_len) ->
        let plaintext = read_chunk t chunk in
        if String.length plaintext <> chunk.plaintext_size then
          raise (Error ("chunk size mismatch for " ^ chunk.id));
        String.sub plaintext from slice_len)

  let read_range t id ~offset ~length =
    let buffer = Buffer.create length in
    range_slices t id ~offset ~length
    |> Seq.iter (fun slice -> Buffer.add_string buffer slice);
    if Buffer.length buffer <> length then
      raise (Error ("range size mismatch for " ^ id));
    Buffer.contents buffer

  let list t = Catalog.list_objects t.catalog

  let stat t id =
    match Catalog.get_object t.catalog id with
    | None -> raise (Error ("object not found: " ^ id))
    | Some obj -> (obj, Catalog.object_chunks t.catalog id)

  let remove t id =
    match Catalog.get_object t.catalog id with
    | None -> raise (Error ("object not found: " ^ id))
    | Some _ -> ignore (Catalog.delete_object t.catalog id)

  let gc ?now ?grace t =
    let now = match now with Some n -> n | None -> Catalog.now () in
    let grace =
      match grace with Some g -> g | None -> t.config.gc_grace_seconds
    in
    let cutoff = now -. grace in
    let chunks_to_remove = Catalog.chunks_without_refs t.catalog in
    let chunks_removed = List.length chunks_to_remove in
    let locations_removed = ref 0 in
    let intents_removed = ref 0 in
    let packs_removed = ref 0 in
    let affected_packs = Hashtbl.create 16 in
    let freed_by_volume = Hashtbl.create 8 in
    let add_freed volume_id bytes =
      let current =
        match Hashtbl.find_opt freed_by_volume volume_id with
        | Some n -> n
        | None -> 0
      in
      Hashtbl.replace freed_by_volume volume_id (current + bytes)
    in
    Catalog.with_tx t.catalog (fun () ->
        List.iter
          (fun (chunk : Catalog.chunk) ->
            List.iter
              (fun (loc : Catalog.location) ->
                incr locations_removed;
                match loc.pack_id with
                | Some pid when loc.replica_index = 0 ->
                    Catalog.delete_pack_member t.catalog ~pack_id:pid
                      ~chunk_id:chunk.id;
                    Hashtbl.replace affected_packs pid ()
                | _ ->
                    if not (loc.replica_index > 0 && loc.attachment_id = "")
                    then add_freed loc.volume_id loc.frame_length)
              (Catalog.get_locations t.catalog chunk.id);
            Catalog.delete_locations_for_chunk t.catalog chunk.id;
            Catalog.delete_chunk t.catalog chunk.id)
          chunks_to_remove;
        Hashtbl.iter
          (fun pid () ->
            let members = Catalog.get_pack_members t.catalog pid in
            match members with
            | [] -> (
                match Catalog.get_pack t.catalog pid with
                | Some pack ->
                    add_freed pack.volume_id pack.blob_size;
                    Catalog.delete_pack t.catalog pid;
                    incr packs_removed
                | None -> ())
            | _ ->
                Catalog.update_pack_counts t.catalog ~pack_id:pid
                  ~member_count:(List.length members)
                  ~total_bytes:(Catalog.pack_live_bytes t.catalog pid))
          affected_packs;
        Hashtbl.iter
          (fun volume_id bytes ->
            Catalog.update_volume_used t.catalog ~id:volume_id ~delta:(-bytes))
          freed_by_volume;
        let expired = Catalog.expire_intents t.catalog ~cutoff in
        intents_removed := List.length expired);
    let live = Hashtbl.create 64 in
    List.iter
      (fun (loc : Catalog.location) ->
        Hashtbl.replace live loc.attachment_id ();
        Hashtbl.replace live loc.blob_name ())
      (Catalog.list_locations t.catalog);
    List.iter
      (fun (pack : Catalog.pack) ->
        Hashtbl.replace live pack.blob_location ();
        Hashtbl.replace live pack.blob_name ())
      (Catalog.list_packs t.catalog);
    List.iter
      (fun (manifest : Catalog.manifest) ->
        Hashtbl.replace live manifest.attachment_id ();
        Hashtbl.replace live manifest.blob_name ())
      (Catalog.list_manifests t.catalog);
    List.iter
      (fun (intent : Catalog.intent) ->
        List.iter (fun name -> Hashtbl.replace live name ()) intent.blob_names)
      (Catalog.list_intents t.catalog);
    let blobs_removed = ref 0 in
    List.iter
      (fun (location, name) ->
        if not (Hashtbl.mem live location || Hashtbl.mem live name) then
          match B.delete t.blob ~location with
          | Result.Ok () -> incr blobs_removed
          | Result.Error _ -> ())
      (B.list t.blob);
    let messages_removed = ref 0 in
    (match t.remote with
    | None -> ()
    | Some remote ->
        let channels =
          Catalog.list_volumes t.catalog
          |> List.filter_map (fun (volume : Catalog.volume) ->
              if volume.channel_id = "" then None else Some volume.channel_id)
          |> List.sort_uniq compare
        in
        if channels <> [] then begin
          let referenced_names = Hashtbl.create 128 in
          let referenced_ids = Hashtbl.create 128 in
          let add_reference blob_name encoded_location =
            if blob_name <> "" then
              Hashtbl.replace referenced_names blob_name ();
            match remote.describe_location encoded_location with
            | Some loc ->
                Hashtbl.replace referenced_ids loc.Remote.attachment_id ()
            | None -> ()
          in
          List.iter
            (fun (loc : Catalog.location) ->
              add_reference loc.blob_name loc.attachment_id)
            (Catalog.list_locations t.catalog);
          List.iter
            (fun (manifest : Catalog.manifest) ->
              add_reference manifest.blob_name manifest.attachment_id)
            (Catalog.list_manifests t.catalog);
          List.iter
            (fun (pack : Catalog.pack) ->
              add_reference pack.blob_name pack.blob_location)
            (Catalog.list_packs t.catalog);
          List.iter
            (fun (intent : Catalog.intent) ->
              List.iter
                (fun name ->
                  if name <> "" then Hashtbl.replace referenced_names name ())
                intent.blob_names)
            (Catalog.list_intents t.catalog);
          let cutoff = now -. grace in
          let orphan_locations = ref [] in
          List.iter
            (fun channel_id ->
              match scan_channel remote ~channel_id with
              | Result.Error _ -> ()
              | Result.Ok messages ->
                  List.iter
                    (fun (message : Remote.message) ->
                      if message.attachments <> [] then begin
                        let all_unreferenced =
                          List.for_all
                            (fun (attachment : Remote.attachment) ->
                              (not
                                 (Hashtbl.mem referenced_names
                                    attachment.filename))
                              && not
                                   (Hashtbl.mem referenced_ids
                                      attachment.attachment_id))
                            message.attachments
                        in
                        let old_enough =
                          match message.timestamp with
                          | Some timestamp -> timestamp <= cutoff
                          | None -> false
                        in
                        if all_unreferenced && old_enough then
                          List.iter
                            (fun (attachment : Remote.attachment) ->
                              orphan_locations :=
                                {
                                  Remote.channel_id = message.channel_id;
                                  message_id = message.message_id;
                                  attachment_id = attachment.attachment_id;
                                  filename = attachment.filename;
                                }
                                :: !orphan_locations)
                            message.attachments
                      end)
                    messages)
            channels;
          if !orphan_locations <> [] then
            match remote.delete_locations (List.rev !orphan_locations) with
            | Result.Ok count -> messages_removed := count
            | Result.Error _ -> ()
        end);
    {
      chunks_removed;
      locations_removed = !locations_removed;
      intents_removed = !intents_removed;
      blobs_removed = !blobs_removed;
      packs_removed = !packs_removed;
      messages_removed = !messages_removed;
    }

  let remote_location_of_catalog (remote : Remote.ops) (loc : Catalog.location)
      =
    match remote.describe_location loc.attachment_id with
    | Some location -> Some location
    | None ->
        if loc.channel_id <> "" && loc.message_id <> "" then
          Some
            {
              Remote.channel_id = loc.channel_id;
              message_id = loc.message_id;
              attachment_id = loc.attachment_id;
              filename = loc.blob_name;
            }
        else None

  let scrub ?checksum t =
    let checksum =
      match checksum with Some value -> value | None -> t.remote = None
    in
    let failures = ref [] in
    let checked_chunks = ref 0 in
    let checked_locations = ref 0 in
    let now = Catalog.now () in
    List.iter
      (fun (chunk : Catalog.chunk) ->
        incr checked_chunks;
        let locations = Catalog.get_locations t.catalog chunk.id in
        if locations = [] then
          failures := (chunk.id, "no locations") :: !failures
        else
          List.iter
            (fun (loc : Catalog.location) ->
              if loc.state = "present" then begin
                incr checked_locations;
                let result =
                  if checksum then
                    match read_at_location t chunk loc with
                    | Result.Ok _ -> Result.Ok ()
                    | Result.Error e -> Result.Error e
                  else
                    match t.remote with
                    | Some remote -> (
                        match remote_location_of_catalog remote loc with
                        | Some location -> remote.check_location location
                        | None -> (
                            match
                              B.exists t.blob ~location:loc.attachment_id
                            with
                            | true -> Result.Ok ()
                            | false -> Result.Error "missing blob"))
                    | None -> (
                        match read_at_location t chunk loc with
                        | Result.Ok _ -> Result.Ok ()
                        | Result.Error e -> Result.Error e)
                in
                match result with
                | Result.Ok () -> (
                    try
                      Catalog.set_location_verified t.catalog
                        ~chunk_id:loc.chunk_id ~volume_id:loc.volume_id
                        ~replica_index:loc.replica_index ~verified_at:now
                    with _ -> ())
                | Result.Error e -> (
                    failures := (chunk.id, e) :: !failures;
                    try
                      Catalog.mark_location_missing t.catalog
                        ~chunk_id:loc.chunk_id ~volume_id:loc.volume_id
                        ~replica_index:loc.replica_index
                    with _ -> ())
              end)
            locations)
      (Catalog.list_chunks t.catalog);
    {
      checked_chunks = !checked_chunks;
      checked_locations = !checked_locations;
      failures = List.rev !failures;
    }

  let repair ?(checksum = true) t =
    ignore (scrub ~checksum t);
    let now = Catalog.now () in
    let repaired = ref [] in
    let unrecoverable = ref [] in
    let repair_one (chunk : Catalog.chunk) (locations : Catalog.location list)
        (bad : Catalog.location) =
      let candidates =
        List.filter
          (fun (loc : Catalog.location) ->
            loc.state = "present"
            && (loc.volume_id <> bad.volume_id
               || loc.replica_index <> bad.replica_index))
          locations
      in
      let rec find_source = function
        | [] -> Result.Error "no other present location"
        | (source : Catalog.location) :: rest -> (
            match read_container t source with
            | Result.Error e -> find_source rest
            | Result.Ok container -> (
                match container_matches t chunk container with
                | Result.Ok () -> Result.Ok (source, container)
                | Result.Error _ -> find_source rest))
      in
      match find_source candidates with
      | Result.Error message ->
          unrecoverable := (chunk.id, message) :: !unrecoverable
      | Result.Ok (source, container) -> (
          let sequence =
            match Naming.decode source.blob_name with
            | Some name -> name.Naming.sequence
            | None -> 0
          in
          let blob_name =
            Naming.encode
              {
                kind = Naming.Chunk;
                hash = chunk.id;
                sequence;
                codec = filename_codec chunk.codec;
                flags = chunk.flags;
              }
          in
          let put_result =
            match (bad.replica_index, t.replica) with
            | index, Some replica when index > 0 -> (
                match Catalog.get_volume t.catalog bad.volume_id with
                | Some volume when volume.channel_id <> "" ->
                    Result.map fst
                      (put_replica t (replica, volume) ~name:blob_name
                         ~data:container)
                | _ -> B.put t.blob ~name:blob_name ~data:container)
            | _ -> B.put t.blob ~name:blob_name ~data:container
          in
          match put_result with
          | Result.Error e -> unrecoverable := (chunk.id, e) :: !unrecoverable
          | Result.Ok new_location -> (
              let channel_id, message_id =
                match t.remote with
                | Some remote -> (
                    match remote.describe_location new_location with
                    | Some loc -> (loc.Remote.channel_id, loc.message_id)
                    | None -> (bad.channel_id, ""))
                | None -> (bad.channel_id, "")
              in
              try
                Catalog.with_tx t.catalog (fun () ->
                    Catalog.upsert_location t.catalog
                      {
                        bad with
                        channel_id;
                        message_id;
                        attachment_id = new_location;
                        verified_at = Some now;
                        state = "present";
                        blob_name;
                        pack_id = None;
                        frame_offset = 0;
                        frame_length = String.length container;
                      };
                    (match bad.pack_id with
                    | Some pack_id when bad.replica_index = 0 ->
                        Catalog.delete_pack_member t.catalog ~pack_id
                          ~chunk_id:chunk.id;
                        let members =
                          Catalog.get_pack_members t.catalog pack_id
                        in
                        if members = [] then
                          match Catalog.get_pack t.catalog pack_id with
                          | Some pack ->
                              Catalog.delete_pack t.catalog pack_id;
                              Catalog.update_volume_used t.catalog
                                ~id:pack.volume_id ~delta:(-pack.blob_size)
                          | None -> ()
                        else
                          Catalog.update_pack_counts t.catalog ~pack_id
                            ~member_count:(List.length members)
                            ~total_bytes:
                              (Catalog.pack_live_bytes t.catalog pack_id)
                    | _ -> ());
                    if bad.replica_index > 0 && bad.attachment_id = "" then
                      Catalog.update_volume_used t.catalog ~id:bad.volume_id
                        ~delta:bad.frame_length;
                    repaired := (chunk.id, bad.replica_index) :: !repaired)
              with exn ->
                unrecoverable :=
                  (chunk.id, Printexc.to_string exn) :: !unrecoverable))
    in
    List.iter
      (fun (chunk : Catalog.chunk) ->
        let locations = Catalog.get_locations t.catalog chunk.id in
        let bad_locations =
          List.filter
            (fun (loc : Catalog.location) -> loc.state <> "present")
            locations
        in
        List.iter (repair_one chunk locations) bad_locations)
      (Catalog.list_chunks t.catalog);
    { repaired = List.rev !repaired; unrecoverable = List.rev !unrecoverable }

  let rebuild ?(channels = []) t =
    let remote =
      match t.remote with
      | Some remote -> remote
      | None -> raise (Error "rebuild requires a remote backend")
    in
    let now = Catalog.now () in
    let catalog_channels =
      Catalog.list_volumes t.catalog
      |> List.filter_map (fun (volume : Catalog.volume) ->
          if volume.channel_id = "" then None else Some volume.channel_id)
    in
    let replica_channels =
      match t.replica with
      | Some replica -> List.filter (fun c -> c <> "") replica.replica_channels
      | None -> []
    in
    let channels =
      List.sort_uniq compare
        (channels @ catalog_channels @ t.config.discord_channels
       @ replica_channels)
    in
    let errors = ref [] in
    let messages_scanned = ref 0 in
    let manifest_records = ref [] in
    let chunk_records = ref [] in
    let pack_records = ref [] in
    let scanned_channels = ref [] in
    List.iter
      (fun channel_id ->
        match scan_channel remote ~channel_id with
        | Result.Error e ->
            errors := ("channel " ^ channel_id ^ ": " ^ e) :: !errors
        | Result.Ok messages ->
            scanned_channels := channel_id :: !scanned_channels;
            List.iter
              (fun (message : Remote.message) ->
                incr messages_scanned;
                List.iter
                  (fun (attachment : Remote.attachment) ->
                    match Naming.decode attachment.filename with
                    | None -> ()
                    | Some name -> (
                        let location : Remote.location =
                          {
                            channel_id = message.channel_id;
                            message_id = message.message_id;
                            attachment_id = attachment.attachment_id;
                            filename = attachment.filename;
                          }
                        in
                        let scanned = { name; attachment; message; location } in
                        match name.kind with
                        | Naming.Chunk ->
                            chunk_records := scanned :: !chunk_records
                        | Naming.Pack ->
                            pack_records := scanned :: !pack_records
                        | Naming.Manifest -> (
                            let encoded = remote.encode_location location in
                            match B.get t.blob ~location:encoded with
                            | Result.Error e ->
                                errors :=
                                  ("manifest " ^ attachment.filename ^ ": " ^ e)
                                  :: !errors
                            | Result.Ok data -> (
                                match Manifest.of_json data with
                                | Result.Error e ->
                                    errors :=
                                      ("manifest " ^ attachment.filename ^ ": "
                                     ^ e)
                                      :: !errors
                                | Result.Ok manifest ->
                                    manifest_records :=
                                      {
                                        manifest;
                                        manifest_attachment = attachment;
                                        manifest_message = message;
                                        manifest_location = location;
                                      }
                                      :: !manifest_records))))
                  message.attachments)
              messages)
      channels;
    let chunk_copies_by_name = Hashtbl.create 128 in
    let chunk_copies_by_id = Hashtbl.create 128 in
    List.iter
      (fun (scanned : scanned_attachment) ->
        Hashtbl.add chunk_copies_by_name scanned.attachment.filename scanned;
        if scanned.name.kind = Naming.Chunk then
          Hashtbl.add chunk_copies_by_id scanned.name.hash scanned)
      !chunk_records;
    let pack_copies = Hashtbl.create 64 in
    List.iter
      (fun (scanned : scanned_attachment) ->
        Hashtbl.add pack_copies scanned.name.hash scanned)
      !pack_records;
    let newer_chunk (scanned : scanned_attachment) (old : scanned_attachment) =
      compare_message_id scanned.message.message_id old.message.message_id >= 0
    in
    let newer_pack (scanned : scanned_attachment) (old : scanned_attachment) =
      let by_sequence = Int.compare scanned.name.sequence old.name.sequence in
      if by_sequence <> 0 then by_sequence > 0 else newer_chunk scanned old
    in
    let latest newer copies =
      List.fold_left
        (fun acc scanned ->
          match acc with
          | Some old when not (newer scanned old) -> acc
          | _ -> Some scanned)
        None copies
    in
    let select_copy newer ~primary_channel ~replica_index copies =
      let in_primary (scanned : scanned_attachment) =
        scanned.location.channel_id = primary_channel
      in
      if replica_index = 0 then
        match latest newer (List.filter in_primary copies) with
        | Some _ as found -> found
        | None -> latest newer copies
      else
        latest newer
          (List.filter (fun scanned -> not (in_primary scanned)) copies)
    in
    let pack_by_id = Hashtbl.create 64 in
    Hashtbl.iter
      (fun pack_id _ ->
        if not (Hashtbl.mem pack_by_id pack_id) then
          match latest newer_pack (Hashtbl.find_all pack_copies pack_id) with
          | Some scanned -> Hashtbl.replace pack_by_id pack_id scanned
          | None -> ())
      pack_copies;
    let primary_pack_by_id = Hashtbl.create 64 in
    let manifest_by_object = Hashtbl.create 64 in
    List.iter
      (fun (scanned : scanned_manifest) ->
        let object_id = scanned.manifest.object_info.id in
        let replace =
          match Hashtbl.find_opt manifest_by_object object_id with
          | None -> true
          | Some (old : scanned_manifest) ->
              compare_message_id scanned.manifest_message.message_id
                old.manifest_message.message_id
              >= 0
        in
        if replace then Hashtbl.replace manifest_by_object object_id scanned)
      !manifest_records;
    let volumes_by_channel = Hashtbl.create 8 in
    let volume_for_channel channel_id =
      match Hashtbl.find_opt volumes_by_channel channel_id with
      | Some volume -> volume
      | None ->
          let volume =
            match Catalog.get_volume_by_channel t.catalog channel_id with
            | Some volume -> volume
            | None -> (
                let manifest_volume =
                  Hashtbl.fold
                    (fun _ (scanned : scanned_manifest) acc ->
                      match acc with
                      | Some _ -> acc
                      | None -> (
                          match scanned.manifest.volume with
                          | Some volume when volume.channel_id = channel_id ->
                              Some volume
                          | _ -> None))
                    manifest_by_object None
                in
                match manifest_volume with
                | Some volume ->
                    Catalog.upsert_volume t.catalog ~id:volume.id
                      ~guild_id:volume.guild_id ~channel_id
                      ~max_file_bytes:
                        (if volume.max_file_bytes > 0 then volume.max_file_bytes
                         else t.config.default_max_file_bytes)
                | None ->
                    let id =
                      "vol-"
                      ^ String.sub
                          (Crypto.blake2b_256 ("channel:" ^ channel_id))
                          0 16
                    in
                    Catalog.upsert_volume t.catalog ~id
                      ~guild_id:t.config.discord_guild_id ~channel_id
                      ~max_file_bytes:t.config.default_max_file_bytes)
          in
          Hashtbl.replace volumes_by_channel channel_id volume;
          volume
    in
    let objects_written = ref 0 in
    let chunks_written = ref 0 in
    let locations_written = ref 0 in
    let packs_written = ref 0 in
    let manifests_written = ref 0 in
    let pack_members = Hashtbl.create 128 in
    (try
       Catalog.with_tx t.catalog (fun () ->
           Hashtbl.iter
             (fun _ (scanned : scanned_manifest) ->
               let manifest = scanned.manifest in
               let object_info = manifest.object_info in
               let volume =
                 volume_for_channel scanned.manifest_message.channel_id
               in
               let created_at =
                 if object_info.created_at > 0.0 then object_info.created_at
                 else
                   Option.value scanned.manifest_message.timestamp ~default:now
               in
               Catalog.upsert_object t.catalog
                 {
                   Catalog.id = object_info.id;
                   owner = object_info.owner;
                   name = object_info.name;
                   size = object_info.size;
                   whole_hash = object_info.whole_hash;
                   codec_summary = object_info.codec_summary;
                   preview_ref = None;
                   state = "committed";
                   wrapped_key = object_info.wrapped_key;
                   created_at;
                 };
               incr objects_written;
               let manifest_encoded =
                 remote.encode_location scanned.manifest_location
               in
               Catalog.upsert_manifest t.catalog
                 {
                   Catalog.object_id = object_info.id;
                   volume_id = volume.id;
                   channel_id = scanned.manifest_location.channel_id;
                   message_id = scanned.manifest_location.message_id;
                   attachment_id = manifest_encoded;
                   blob_name = scanned.manifest_attachment.filename;
                   created_at;
                 };
               incr manifests_written;
               let chunks =
                 List.sort
                   (fun (a : Manifest.chunk) (b : Manifest.chunk) ->
                     Int.compare a.ordinal b.ordinal)
                   manifest.chunks
               in
               List.iter
                 (fun (entry : Manifest.chunk) ->
                   let resolved = ref [] in
                   let entry_locations =
                     if entry.locations = [] then
                       [
                         {
                           Manifest.volume_id = volume.id;
                           replica_index = 0;
                           pack_id = None;
                           frame_offset = 0;
                           frame_length =
                             Option.value entry.stored_size ~default:0;
                           blob_name = "";
                         };
                       ]
                     else entry.locations
                   in
                   List.iter
                     (fun (manifest_location : Manifest.location) ->
                       let copy_index = manifest_location.replica_index in
                       let primary_channel =
                         match manifest.volume with
                         | Some volume when volume.channel_id <> "" ->
                             volume.channel_id
                         | _ -> scanned.manifest_message.channel_id
                       in
                       let location_volume_id channel_id =
                         if
                           manifest_location.volume_id <> ""
                           && Catalog.get_volume t.catalog
                                manifest_location.volume_id
                              <> None
                         then manifest_location.volume_id
                         else (volume_for_channel channel_id).id
                       in
                       match manifest_location.pack_id with
                       | Some pack_id -> (
                           match
                             select_copy newer_pack ~primary_channel
                               ~replica_index:copy_index
                               (Hashtbl.find_all pack_copies pack_id)
                           with
                           | None ->
                               errors :=
                                 ("missing pack " ^ pack_id ^ " for chunk "
                                ^ entry.id)
                                 :: !errors
                           | Some (pack : scanned_attachment) ->
                               let encoded =
                                 remote.encode_location pack.location
                               in
                               let frame_offset =
                                 manifest_location.frame_offset
                               in
                               let frame_length =
                                 manifest_location.frame_length
                               in
                               resolved :=
                                 (encoded, frame_offset, frame_length)
                                 :: !resolved;
                               if copy_index = 0 then begin
                                 Hashtbl.replace primary_pack_by_id pack_id pack;
                                 Hashtbl.replace pack_members (pack_id, entry.id)
                                   (frame_offset, frame_length)
                               end;
                               Catalog.upsert_location t.catalog
                                 {
                                   Catalog.chunk_id = entry.id;
                                   volume_id =
                                     location_volume_id pack.location.channel_id;
                                   channel_id = pack.location.channel_id;
                                   message_id = pack.location.message_id;
                                   attachment_id = encoded;
                                   replica_index =
                                     manifest_location.replica_index;
                                   verified_at = Some now;
                                   state = "present";
                                   blob_name = pack.attachment.filename;
                                   pack_id = Some pack_id;
                                   frame_offset;
                                   frame_length;
                                 };
                               incr locations_written)
                       | None -> (
                           let chosen =
                             let select =
                               select_copy newer_chunk ~primary_channel
                                 ~replica_index:copy_index
                             in
                             let by_name =
                               if manifest_location.blob_name <> "" then
                                 Hashtbl.find_all chunk_copies_by_name
                                   manifest_location.blob_name
                                 |> List.filter
                                      (fun (copy : scanned_attachment) ->
                                        copy.name.hash = entry.id)
                                 |> select
                               else None
                             in
                             match by_name with
                             | Some _ as found -> found
                             | None ->
                                 select
                                   (Hashtbl.find_all chunk_copies_by_id entry.id)
                           in
                           match chosen with
                           | None ->
                               errors :=
                                 ("missing chunk attachment for " ^ entry.id)
                                 :: !errors
                           | Some (scanned : scanned_attachment) ->
                               let encoded =
                                 remote.encode_location scanned.location
                               in
                               let frame_length =
                                 if manifest_location.frame_length > 0 then
                                   manifest_location.frame_length
                                 else
                                   match entry.stored_size with
                                   | Some size -> size
                                   | None ->
                                       Option.value scanned.attachment.size
                                         ~default:0
                               in
                               resolved :=
                                 (encoded, 0, frame_length) :: !resolved;
                               Catalog.upsert_location t.catalog
                                 {
                                   Catalog.chunk_id = entry.id;
                                   volume_id =
                                     location_volume_id
                                       scanned.location.channel_id;
                                   channel_id = scanned.location.channel_id;
                                   message_id = scanned.location.message_id;
                                   attachment_id = encoded;
                                   replica_index =
                                     manifest_location.replica_index;
                                   verified_at = Some now;
                                   state = "present";
                                   blob_name = scanned.attachment.filename;
                                   pack_id = None;
                                   frame_offset = 0;
                                   frame_length;
                                 };
                               incr locations_written))
                     entry_locations;
                   let header_result = ref None in
                   let container_length = ref None in
                   let needs_header =
                     entry.plaintext_size = None
                     || entry.nonce = None || entry.stored_size = None
                     || entry.container_version = None
                   in
                   (if needs_header then
                      match List.rev !resolved with
                      | (encoded, offset, length) :: _ -> (
                          match B.get t.blob ~location:encoded with
                          | Result.Error e ->
                              errors :=
                                ("chunk " ^ entry.id ^ " header fetch: " ^ e)
                                :: !errors
                          | Result.Ok blob ->
                              if
                                offset >= 0 && length >= 0
                                && offset + length <= String.length blob
                              then (
                                let container = String.sub blob offset length in
                                container_length :=
                                  Some (String.length container);
                                match Crypto.parse_header container with
                                | Result.Ok header ->
                                    header_result := Some header
                                | Result.Error e ->
                                    errors :=
                                      ("chunk " ^ entry.id ^ " header: " ^ e)
                                      :: !errors))
                      | [] -> ());
                   let plaintext_size =
                     match entry.plaintext_size with
                     | Some value -> value
                     | None -> (
                         match !header_result with
                         | Some (header : Crypto.header) ->
                             header.plaintext_size
                         | None -> 0)
                   in
                   let stored_size =
                     match entry.stored_size with
                     | Some value -> value
                     | None -> (
                         match !container_length with
                         | Some length -> length
                         | None -> (
                             match !header_result with
                             | Some (header : Crypto.header) ->
                                 header.plaintext_size
                             | None -> 0))
                   in
                   let nonce =
                     match entry.nonce with
                     | Some value -> value
                     | None -> (
                         match !header_result with
                         | Some (header : Crypto.header) -> header.nonce
                         | None -> "")
                   in
                   let container_version =
                     match entry.container_version with
                     | Some value -> value
                     | None -> (
                         match !header_result with
                         | Some (header : Crypto.header) -> header.version
                         | None -> Crypto.format_version)
                   in
                   let key_ref =
                     match entry.key_ref with
                     | Some value when value <> "" -> value
                     | _ -> manifest.object_info.wrapped_key
                   in
                   Catalog.upsert_chunk t.catalog
                     {
                       Catalog.id = entry.id;
                       plaintext_size;
                       stored_size;
                       codec = entry.codec;
                       nonce;
                       key_ref;
                       flags = entry.flags;
                       container_version;
                       created_at;
                     };
                   incr chunks_written;
                   Catalog.upsert_chunk_ref t.catalog ~chunk_id:entry.id
                     ~object_id:object_info.id ~ordinal:entry.ordinal)
                 chunks)
             manifest_by_object;
           let pack_ids =
             Hashtbl.fold
               (fun (pack_id, _) _ acc ->
                 if List.mem pack_id acc then acc else pack_id :: acc)
               pack_members []
           in
           List.iter
             (fun pack_id ->
               let members =
                 Hashtbl.fold
                   (fun (pid, cid) (offset, length) acc ->
                     if pid = pack_id then (cid, offset, length) :: acc else acc)
                   pack_members []
                 |> List.sort (fun (cid_a, off_a, _) (cid_b, off_b, _) ->
                     let by_offset = Int.compare off_a off_b in
                     if by_offset <> 0 then by_offset
                     else String.compare cid_a cid_b)
               in
               if members <> [] then
                 let pack =
                   match Hashtbl.find_opt primary_pack_by_id pack_id with
                   | Some _ as found -> found
                   | None -> Hashtbl.find_opt pack_by_id pack_id
                 in
                 match pack with
                 | None ->
                     errors :=
                       ("missing pack attachment for " ^ pack_id) :: !errors
                 | Some (pack : scanned_attachment) ->
                     let volume = volume_for_channel pack.message.channel_id in
                     let total_bytes =
                       List.fold_left
                         (fun total (_, _, length) -> total + length)
                         0 members
                     in
                     let blob_size =
                       match pack.attachment.size with
                       | Some size -> size
                       | None -> (
                           match
                             B.get t.blob
                               ~location:(remote.encode_location pack.location)
                           with
                           | Result.Ok blob -> String.length blob
                           | Result.Error _ -> 0)
                     in
                     let member_count = List.length members in
                     let sealed =
                       member_count >= t.config.pack_max_objects
                       || total_bytes >= t.config.pack_max_bytes
                     in
                     let created_at =
                       Option.value pack.message.timestamp ~default:now
                     in
                     Catalog.upsert_pack t.catalog
                       {
                         Catalog.id = pack_id;
                         volume_id = volume.id;
                         blob_name = pack.attachment.filename;
                         blob_location = remote.encode_location pack.location;
                         sealed;
                         member_count;
                         total_bytes;
                         blob_size;
                         created_at;
                         updated_at = created_at;
                       };
                     List.iteri
                       (fun ordinal (cid, offset, length) ->
                         Catalog.upsert_pack_member t.catalog
                           {
                             Catalog.pack_id;
                             chunk_id = cid;
                             ordinal;
                             frame_offset = offset;
                             frame_length = length;
                           })
                       members;
                     incr packs_written)
             pack_ids)
     with exn -> (
       match exn with
       | Catalog.Error e -> raise (Error e)
       | Error _ as error -> raise error
       | _ -> raise exn));
    {
      channels_scanned = List.length (List.sort_uniq compare !scanned_channels);
      messages_scanned = !messages_scanned;
      objects = !objects_written;
      chunks = !chunks_written;
      locations = !locations_written;
      packs = !packs_written;
      manifests = !manifests_written;
      errors = List.rev !errors;
    }

  let fsck t =
    let errors = ref [] in
    let error msg = errors := msg :: !errors in
    let objects = Catalog.list_objects t.catalog in
    let chunks = Catalog.list_chunks t.catalog in
    let chunk_ids = Hashtbl.create (List.length chunks + 8) in
    List.iter
      (fun (c : Catalog.chunk) -> Hashtbl.replace chunk_ids c.id ())
      chunks;
    let locations = Catalog.list_locations t.catalog in
    let intents = Catalog.list_intents t.catalog in
    let packs = Catalog.list_packs t.catalog in
    let pack_by_id = Hashtbl.create (List.length packs + 8) in
    List.iter
      (fun (p : Catalog.pack) -> Hashtbl.replace pack_by_id p.id p)
      packs;
    let refs_by_object = Hashtbl.create (List.length objects + 8) in
    let raw_refs =
      Catalog.query t.catalog
        "SELECT object_id, ordinal, chunk_id FROM chunk_refs ORDER BY \
         object_id, ordinal"
        []
    in
    List.iter
      (fun row ->
        let object_id = Catalog.req_text row 0 in
        let ordinal = Catalog.req_int row 1 in
        let chunk_id = Catalog.req_text row 2 in
        let current =
          match Hashtbl.find_opt refs_by_object object_id with
          | Some xs -> xs
          | None -> []
        in
        Hashtbl.replace refs_by_object object_id ((ordinal, chunk_id) :: current);
        if not (Hashtbl.mem chunk_ids chunk_id) then
          error ("chunk_refs references missing chunk " ^ chunk_id))
      raw_refs;
    List.iter
      (fun (obj : Catalog.object_info) ->
        let refs =
          match Hashtbl.find_opt refs_by_object obj.id with
          | Some xs -> List.rev xs
          | None -> []
        in
        let expected_ordinal = ref 0 in
        let total = ref 0 in
        List.iter
          (fun (ordinal, chunk_id) ->
            if ordinal <> !expected_ordinal then
              error
                (Printf.sprintf
                   "object %s has non-contiguous ordinal %d (expected %d)"
                   obj.id ordinal !expected_ordinal);
            incr expected_ordinal;
            if obj.preview_ref = Some chunk_id then
              error
                ("object " ^ obj.id ^ " has preview chunk in ordered chunk list");
            match Catalog.get_chunk t.catalog chunk_id with
            | Some chunk -> total := !total + chunk.plaintext_size
            | None -> ())
          refs;
        if !total <> obj.size then
          error
            (Printf.sprintf "object %s size mismatch: catalog %d vs chunks %d"
               obj.id obj.size !total);
        (match obj.preview_ref with
        | Some pid when not (Hashtbl.mem chunk_ids pid) ->
            error ("object " ^ obj.id ^ " preview_ref missing chunk " ^ pid)
        | _ -> ());
        try
          let data = get t obj.id in
          if Crypto.blake2b_256 data <> obj.whole_hash then
            error ("object " ^ obj.id ^ " whole hash mismatch")
        with exn ->
          error ("object " ^ obj.id ^ " unreadable: " ^ Printexc.to_string exn))
      objects;
    let locations_by_chunk = Hashtbl.create (List.length locations + 8) in
    List.iter
      (fun (loc : Catalog.location) ->
        let current =
          match Hashtbl.find_opt locations_by_chunk loc.chunk_id with
          | Some xs -> xs
          | None -> []
        in
        Hashtbl.replace locations_by_chunk loc.chunk_id (loc :: current);
        if not (Hashtbl.mem chunk_ids loc.chunk_id) then
          error ("location references missing chunk " ^ loc.chunk_id);
        match Naming.decode loc.blob_name with
        | None -> error ("location has invalid blob filename " ^ loc.blob_name)
        | Some name -> (
            match loc.pack_id with
            | None ->
                if name.Naming.kind <> Naming.Chunk then
                  error
                    ("standalone location filename is not a chunk: "
                   ^ loc.blob_name)
                else if name.hash <> loc.chunk_id then
                  error
                    ("location filename hash does not match chunk "
                   ^ loc.chunk_id)
            | Some pid ->
                if name.Naming.kind <> Naming.Pack then
                  error
                    ("pack location filename is not a pack: " ^ loc.blob_name)
                else if name.hash <> pid then
                  error
                    ("pack location filename hash does not match pack " ^ pid)))
      locations;
    List.iter
      (fun (chunk : Catalog.chunk) ->
        let locs =
          match Hashtbl.find_opt locations_by_chunk chunk.id with
          | Some xs -> List.rev xs
          | None -> []
        in
        if locs = [] then error ("chunk " ^ chunk.id ^ " has no locations")
        else
          List.iter
            (fun (loc : Catalog.location) ->
              if loc.state = "present" then
                begin if not (B.exists t.blob ~location:loc.attachment_id) then
                  error ("missing blob for chunk " ^ chunk.id)
                else
                  match read_at_location t chunk loc with
                  | Result.Ok _ -> ()
                  | Result.Error e ->
                      error ("chunk " ^ chunk.id ^ " is corrupt: " ^ e)
                end)
            locs)
      chunks;
    List.iter
      (fun (pack : Catalog.pack) ->
        let members = Catalog.get_pack_members t.catalog pack.id in
        if pack.member_count <> List.length members then
          error
            (Printf.sprintf "pack %s member_count %d but %d members" pack.id
               pack.member_count (List.length members));
        let live_bytes = Catalog.pack_live_bytes t.catalog pack.id in
        if pack.total_bytes <> live_bytes then
          error
            (Printf.sprintf "pack %s total_bytes %d but members sum %d" pack.id
               pack.total_bytes live_bytes);
        if not (B.exists t.blob ~location:pack.blob_location) then
          error ("missing pack blob " ^ pack.blob_location)
        else
          match B.get t.blob ~location:pack.blob_location with
          | Result.Error e -> error ("cannot read pack blob: " ^ e)
          | Result.Ok data ->
              if not (Pack.has_valid_header data) then
                error ("pack " ^ pack.id ^ " has invalid header")
              else if pack.blob_size <> String.length data then
                error
                  (Printf.sprintf "pack %s blob_size %d but blob has %d bytes"
                     pack.id pack.blob_size (String.length data))
              else
                List.iter
                  (fun (m : Catalog.pack_member) ->
                    if
                      m.frame_offset < String.length Pack.magic
                      || m.frame_offset + m.frame_length > String.length data
                    then error ("pack member out of bounds: " ^ m.chunk_id);
                    if not (Hashtbl.mem chunk_ids m.chunk_id) then
                      error
                        ("pack member references missing chunk " ^ m.chunk_id))
                  members)
      packs;
    let pack_members = Catalog.list_pack_members t.catalog in
    List.iter
      (fun (m : Catalog.pack_member) ->
        if not (Hashtbl.mem pack_by_id m.pack_id) then
          error ("pack_members references missing pack " ^ m.pack_id))
      pack_members;
    let raw_pack_locations =
      Catalog.query t.catalog
        "SELECT COUNT(*) FROM locations l LEFT JOIN packs p ON p.id = \
         l.pack_id WHERE l.pack_id IS NOT NULL AND p.id IS NULL"
        []
    in
    (match raw_pack_locations with
    | [ row ] ->
        if Catalog.req_int row 0 > 0 then
          error "locations reference missing pack"
    | _ -> ());
    {
      ok = !errors = [];
      errors = List.rev !errors;
      objects = List.length objects;
      chunks = List.length chunks;
      locations = List.length locations;
      intents = List.length intents;
      packs = List.length packs;
    }
end

module Local = Make (Local_blob_store)
