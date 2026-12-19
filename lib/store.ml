exception Error of string

type gc_report = {
  chunks_removed : int;
  locations_removed : int;
  intents_removed : int;
  blobs_removed : int;
  packs_removed : int;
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

module Make (B : Blob_store.S) = struct
  type t = {
    config : Config.t;
    catalog : Catalog.t;
    blob : B.t;
    master_key : string;
  }

  let create_with (config : Config.t) blob =
    let master_key =
      match Crypto.parse_master_key config.master_key with
      | Result.Ok _ -> String.trim config.master_key
      | Result.Error e -> raise (Error e)
    in
    mkdir_p (Filename.dirname config.catalog_path);
    mkdir_p config.blob_dir;
    let catalog = Catalog.open_ config.catalog_path in
    { config; catalog; blob; master_key }

  let create (config : Config.t) =
    let blob = B.create config.blob_dir in
    create_with config blob

  let close t = Catalog.close t.catalog
  let catalog t = t.catalog
  let backend t = t.blob
  let config t = t.config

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

  let store_standalone t ~(volume : Catalog.volume) ~object_id ~ordinal
      ~(chunk : Catalog.chunk) ~container ~now =
    let blob_name =
      Naming.encode
        {
          kind = Naming.Chunk;
          hash = chunk.Catalog.id;
          sequence = ordinal;
          codec = filename_codec chunk.codec;
          flags = 0;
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
           Catalog.delete_intent t.catalog intent.id)
     with exn -> (
       match exn with Catalog.Error e -> raise (Error e) | _ -> raise exn));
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
                    if loc.pack_id = None then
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
    (try
       Catalog.with_tx t.catalog (fun () ->
           Catalog.insert_object t.catalog object_info;
           List.iteri
             (fun ordinal (chunk : Catalog.chunk) ->
               Catalog.add_chunk_ref t.catalog ~chunk_id:chunk.id ~object_id
                 ~ordinal)
             chunks)
     with exn -> (
       match exn with Catalog.Error e -> raise (Error e) | _ -> raise exn));
    object_info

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
                | Some pid ->
                    Catalog.delete_pack_member t.catalog ~pack_id:pid
                      ~chunk_id:chunk.id;
                    Hashtbl.replace affected_packs pid ()
                | None -> add_freed loc.volume_id loc.frame_length)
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
    {
      chunks_removed;
      locations_removed = !locations_removed;
      intents_removed = !intents_removed;
      blobs_removed = !blobs_removed;
      packs_removed = !packs_removed;
    }

  let scrub t =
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
                match read_at_location t chunk loc with
                | Result.Ok _ -> (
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
                  | Error e -> error ("chunk " ^ chunk.id ^ " is corrupt: " ^ e)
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
