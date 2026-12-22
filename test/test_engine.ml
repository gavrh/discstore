open Discstore

let failures = ref []
let tests_run = ref 0
let fail name msg = failures := (name ^ ": " ^ msg) :: !failures
let check name condition msg = if not condition then fail name msg

let check_equal name a b =
  if a <> b then fail name (Printf.sprintf "expected %S, got %S" b a)

let check_raises name f =
  let raised =
    try
      ignore (f ());
      false
    with _ -> true
  in
  check name raised "expected an exception"

let run name f =
  incr tests_run;
  try f () with exn -> fail name ("uncaught " ^ Printexc.to_string exn)

let rec mkdir_p path =
  if path = "" || path = "." || path = "/" then ()
  else if Sys.file_exists path then ()
  else begin
    mkdir_p (Filename.dirname path);
    try Sys.mkdir path 0o700 with Sys_error _ -> ()
  end

let rec remove_tree path =
  if Sys.file_exists path then
    if Sys.is_directory path then begin
      Sys.readdir path
      |> Array.iter (fun name -> remove_tree (Filename.concat path name));
      Sys.rmdir path
    end
    else Sys.remove path

let temp_root =
  let base =
    if Sys.file_exists "/tmp/opencode" then "/tmp/opencode"
    else Filename.get_temp_dir_name ()
  in
  base

let make_temp_dir label =
  let dir =
    Filename.concat temp_root
      ("discstore-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key () =
  match Sys.getenv_opt "DISCSTORE_MASTER_KEY" with
  | Some key -> key
  | None -> failwith "DISCSTORE_MASTER_KEY must be set for tests"

let make_config ?(pack_enabled = true) ?(pack_max_objects = 64)
    ?(pack_max_bytes = 4 * 1024 * 1024) ?(pack_max_object_bytes = 1024 * 1024)
    ?(gc_grace_seconds = 3600.0) dir =
  let base = Config.default ~data_dir:dir ~master_key:(master_key ()) () in
  {
    base with
    pack_enabled;
    pack_max_objects;
    pack_max_bytes;
    pack_max_object_bytes;
    gc_grace_seconds;
  }

let with_store ?(pack_enabled = true) ?(pack_max_objects = 64)
    ?(pack_max_bytes = 4 * 1024 * 1024) ?(pack_max_object_bytes = 1024 * 1024)
    ?(gc_grace_seconds = 3600.0) label f =
  let dir = make_temp_dir label in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config =
        make_config ~pack_enabled ~pack_max_objects ~pack_max_bytes
          ~pack_max_object_bytes ~gc_grace_seconds dir
      in
      let store = Store.Local.create config in
      Fun.protect
        ~finally:(fun () -> Store.Local.close store)
        (fun () ->
          ignore (Store.Local.volume_add store ~id:"vol-test" ());
          f dir config store))

let random_bytes_state = ref 0x123456789abcdefL

let pseudo_random_bytes len =
  let out = Bytes.create len in
  let x = ref !random_bytes_state in
  for i = 0 to len - 1 do
    x := Int64.logxor !x (Int64.shift_left !x 13);
    x := Int64.logxor !x (Int64.shift_right_logical !x 7);
    x := Int64.logxor !x (Int64.shift_left !x 17);
    random_bytes_state := !x;
    Bytes.set out i (Char.chr (Int64.to_int (Int64.logand !x 0xffL)))
  done;
  Bytes.unsafe_to_string out

let patterned_bytes len pattern =
  let plen = String.length pattern in
  String.init len (fun i -> pattern.[i mod plen])

let assert_roundtrip label store data =
  let obj = Store.Local.put store ~name:label data in
  let got = Store.Local.get store obj.id in
  check_equal ("roundtrip " ^ label) got data;
  let obj2, chunks = Store.Local.stat store obj.id in
  check
    ("roundtrip " ^ label ^ " size")
    (obj2.size = String.length data)
    "size mismatch";
  ignore chunks;
  obj

let test_codec () =
  let random = pseudo_random_bytes 65536 in
  check "codec random stored"
    (Codec.choose ~level:3 random = Codec.Stored)
    "random should be stored";
  let text = patterned_bytes 65536 "hello world compressor " in
  check "codec text zstd"
    (Codec.choose ~level:3 text = Codec.Zstd)
    "text should be zstd";
  let jpeg = "\xff\xd8\xff" ^ patterned_bytes 2000 "aaaa" in
  check "codec magic stored"
    (Codec.choose ~level:3 jpeg = Codec.Stored)
    "jpeg magic should be stored";
  List.iter
    (fun codec ->
      let compressed = Codec.compress ~level:3 codec text in
      let restored =
        Codec.decompress ~plaintext_size:(String.length text) codec compressed
      in
      check_equal ("codec roundtrip " ^ Codec.to_string codec) restored text)
    [ Codec.Stored; Codec.Zstd ]

let test_crypto () =
  let master = master_key () in
  let key = Crypto.generate_key () in
  let wrapped = Crypto.wrap_key ~master_key:master ~key in
  (match Crypto.unwrap_key ~master_key:master wrapped with
  | Result.Ok k -> check_equal "unwrap key" k key
  | Result.Error e -> fail "unwrap key" e);
  let plaintext = "some secret bytes" in
  let sealed =
    Crypto.seal ~key ~codec:Codec.Stored ~flags:0 ~level:3 plaintext
  in
  check "container version byte"
    (Char.code sealed.container.[0] = Crypto.format_version)
    "bad version";
  check "container codec byte"
    (Char.code sealed.container.[1] = Codec.to_int Codec.Stored)
    "bad codec";
  (match Crypto.unseal ~key sealed.container with
  | Result.Ok (p, c, f) ->
      check_equal "unseal plaintext" p plaintext;
      check "unseal codec" (c = Codec.Stored) "codec";
      check "unseal flags" (f = 0) "flags"
  | Result.Error e -> fail "unseal" e);
  let tampered = Bytes.of_string sealed.container in
  Bytes.set tampered
    (Bytes.length tampered - 1)
    (Char.chr
       (Char.code (Bytes.get tampered (Bytes.length tampered - 1)) lxor 1));
  (match Crypto.unseal ~key (Bytes.to_string tampered) with
  | Result.Error _ -> ()
  | Result.Ok _ -> fail "tamper" "tampered container should fail authentication");
  let other_key = Crypto.generate_key () in
  match Crypto.unseal ~key:other_key sealed.container with
  | Result.Error _ -> ()
  | Result.Ok _ -> fail "wrong key" "wrong key should fail"

let test_chunker () =
  let params =
    { Chunker.min_size = 4096; target_size = 12288; max_size = 16384 }
  in
  let data = pseudo_random_bytes 200_000 in
  let chunks = Chunker.chunk ~params data in
  check "chunker deterministic"
    (chunks = Chunker.chunk ~params data)
    "chunking not deterministic";
  check "chunker joins" (String.concat "" chunks = data) "chunks do not rejoin";
  let count = List.length chunks in
  List.iteri
    (fun i c ->
      let len = String.length c in
      check "chunker max size" (len <= params.max_size) "chunk above max";
      if i < count - 1 then
        check "chunker min size" (len >= params.min_size)
          "non-final chunk below min")
    chunks;
  let defaults = Chunker.params_for_max_file_bytes (20 * 1024 * 1024) in
  check "chunker default min" (defaults.min_size = 4 * 1024 * 1024) "min";
  check "chunker default target"
    (defaults.target_size = 12 * 1024 * 1024)
    "target";
  check "chunker default max" (defaults.max_size = 16 * 1024 * 1024) "max";
  let constant = String.make ((12 * 1024 * 1024) + 1) 'a' in
  check "chunker target+1 joins"
    (String.concat "" (Chunker.chunk constant) = constant)
    "target+1"

let test_naming () =
  let hash = Crypto.blake2b_256 "x" in
  let name =
    Naming.encode
      { kind = Naming.Chunk; hash; sequence = 7; codec = "z"; flags = 0 }
  in
  match Naming.decode name with
  | Some t ->
      check "naming kind" (t.kind = Naming.Chunk) "kind";
      check_equal "naming hash" t.hash hash;
      check "naming sequence" (t.sequence = 7) "seq";
      check_equal "naming codec" t.codec "z";
      check "naming flags" (t.flags = 0) "flags"
  | None -> fail "naming" "decode failed"

let test_durability_helpers () =
  let hash = Crypto.blake2b_256 "manifest" in
  let manifest_name =
    Naming.encode
      {
        Naming.kind = Naming.Manifest;
        hash;
        sequence = 0;
        codec = "j";
        flags = 0;
      }
  in
  (match Naming.decode manifest_name with
  | Some decoded ->
      check "naming manifest kind"
        (decoded.Naming.kind = Naming.Manifest)
        "manifest kind";
      check_equal "naming manifest hash" decoded.hash hash
  | None -> fail "naming manifest" "decode failed");
  let key = Crypto.generate_key () in
  let sealed =
    Crypto.seal ~key ~codec:Codec.Zstd ~flags:3 ~level:3
      (patterned_bytes 20_000 "header-check-")
  in
  (match Crypto.parse_header sealed.container with
  | Ok header ->
      check "parse header version"
        (header.Crypto.version = Crypto.format_version)
        "version";
      check "parse header codec" (header.codec = Codec.Zstd) "codec";
      check "parse header flags" (header.flags = 3) "flags";
      check "parse header size"
        (header.plaintext_size = 20_000)
        "plaintext size";
      check_equal "parse header nonce" header.nonce sealed.nonce
  | Error e -> fail "parse header" e);
  let manifest : Manifest.t =
    {
      Manifest.version = 1;
      object_info =
        {
          Manifest.id = "obj-1";
          owner = "local";
          name = "file.bin";
          size = 10;
          whole_hash = Crypto.blake2b_256 "0123456789";
          codec_summary = "stored";
          wrapped_key = "wrapped";
          created_at = 1.5;
        };
      chunks =
        [
          {
            Manifest.id = hash;
            ordinal = 0;
            codec = Codec.Stored;
            sequence = 0;
            flags = 0;
            plaintext_size = None;
            stored_size = None;
            nonce = None;
            key_ref = None;
            container_version = None;
            locations =
              [
                {
                  Manifest.volume_id = "vol";
                  replica_index = 0;
                  pack_id = None;
                  frame_offset = 0;
                  frame_length = 0;
                  blob_name = manifest_name;
                };
              ];
          };
        ];
      volume =
        Some
          {
            Manifest.id = "vol";
            guild_id = "guild";
            channel_id = "chan";
            max_file_bytes = 100;
          };
    }
  in
  let encoded = Manifest.encode manifest in
  match Manifest.of_json encoded with
  | Ok decoded ->
      check_equal "manifest object id" decoded.object_info.id "obj-1";
      check "manifest chunks" (List.length decoded.chunks = 1) "chunk count";
      check "manifest optional fields omitted"
        ((List.hd decoded.chunks).plaintext_size = None)
        "optional field should be omitted"
  | Error e -> fail "manifest roundtrip" e

let test_roundtrips () =
  with_store "roundtrips" (fun _dir _config store ->
      let datasets =
        [
          ("empty", "");
          ("one-byte", "x");
          ("small", "hello discstore");
          ("random-small", pseudo_random_bytes 4096);
          ("random-medium", pseudo_random_bytes 1_500_000);
          ("incompressible", pseudo_random_bytes 3_000_000);
          ("compressible", patterned_bytes 2_500_000 "abc123-");
          ("target-plus-one", patterned_bytes ((12 * 1024 * 1024) + 1) "z9");
          ("larger-than-max", patterned_bytes (17 * 1024 * 1024) "maxchunk-");
        ]
      in
      List.iter
        (fun (label, data) ->
          let obj = assert_roundtrip label store data in
          if label = "larger-than-max" then begin
            let _, chunks = Store.Local.stat store obj.id in
            check "larger-than-max has multiple chunks"
              (List.length chunks >= 2)
              "should split";
            List.iter
              (fun (c : Catalog.chunk) ->
                check "chunk <= max"
                  (c.plaintext_size <= 16 * 1024 * 1024)
                  "chunk above max")
              chunks
          end)
        datasets;
      let report = Store.Local.fsck store in
      check "roundtrips fsck" report.ok (String.concat "; " report.errors);
      let scrub = Store.Local.scrub store in
      check "roundtrips scrub" (scrub.failures = []) "scrub failures")

let test_dedup_and_rm () =
  with_store "dedup" (fun _dir _config store ->
      let data = pseudo_random_bytes 2_200_000 in
      let a = assert_roundtrip "dedup-a" store data in
      let chunks_before =
        List.length (Catalog.list_chunks (Store.Local.catalog store))
      in
      let b = assert_roundtrip "dedup-b" store data in
      let chunks_after =
        List.length (Catalog.list_chunks (Store.Local.catalog store))
      in
      check "dedup one chunk set"
        (chunks_before = chunks_after)
        "second copy added chunks";
      check "dedup distinct objects" (a.id <> b.id) "object ids should differ";
      Store.Local.remove store a.id;
      let chunk_ids =
        Catalog.object_chunk_ids (Store.Local.catalog store) b.id
      in
      List.iter
        (fun chunk_id ->
          check "chunk survives first delete"
            (Catalog.get_chunk (Store.Local.catalog store) chunk_id <> None)
            "chunk removed too early")
        chunk_ids;
      check_equal "second copy readable after delete"
        (Store.Local.get store b.id)
        data;
      Store.Local.remove store b.id;
      check "chunk still present before gc"
        (Catalog.list_chunks (Store.Local.catalog store) <> [])
        "chunk should wait for gc";
      let report = Store.Local.gc ~grace:0.0 store in
      check "gc removed chunks" (report.chunks_removed > 0) "no chunks removed";
      check "chunks gone after gc"
        (Catalog.list_chunks (Store.Local.catalog store) = [])
        "chunks remain";
      check "blobs gone after gc"
        (Store.Local.backend store |> Local_blob_store.list = [])
        "blobs remain";
      let fsck = Store.Local.fsck store in
      check "dedup fsck clean" fsck.ok (String.concat "; " fsck.errors))

let test_packing_count () =
  with_store "pack64" (fun _dir _config store ->
      let contents = ref [] in
      for i = 0 to 63 do
        let data =
          Printf.sprintf "small-object-%03d-%s" i (String.make 50 'x')
        in
        contents := (i, data) :: !contents;
        ignore (Store.Local.put store ~name:(Printf.sprintf "obj-%03d" i) data)
      done;
      let packs = Catalog.list_packs (Store.Local.catalog store) in
      check "one pack after 64" (List.length packs = 1) "expected one pack";
      let p = List.hd packs in
      check "pack sealed at 64" p.sealed "pack should seal at 64 objects";
      check "pack member count 64" (p.member_count = 64) "member count";
      check "pack total <= 4MiB" (p.total_bytes <= 4 * 1024 * 1024) "pack limit";
      ignore
        (Store.Local.put store ~name:"obj-064"
           (Printf.sprintf "small-object-064-%s" (String.make 50 'x')));
      let packs2 = Catalog.list_packs (Store.Local.catalog store) in
      check "two packs after 65" (List.length packs2 = 2) "expected two packs";
      let objects = Store.Local.list store in
      check "65 objects" (List.length objects = 65) "object count";
      List.iter
        (fun (i, data) ->
          let obj =
            List.find
              (fun (o : Catalog.object_info) ->
                o.name = Printf.sprintf "obj-%03d" i)
              objects
          in
          check_equal
            ("packed read " ^ string_of_int i)
            (Store.Local.get store obj.id)
            data)
        !contents;
      let obj64 =
        List.find (fun (o : Catalog.object_info) -> o.name = "obj-064") objects
      in
      check_equal "packed read 64"
        (Store.Local.get store obj64.id)
        (Printf.sprintf "small-object-064-%s" (String.make 50 'x'));
      check "pack fsck" (Store.Local.fsck store).ok "fsck")

let test_packing_bytes () =
  with_store "pack4m" (fun _dir _config store ->
      let datas = ref [] in
      for i = 0 to 4 do
        let data = Printf.sprintf "%03d" i ^ pseudo_random_bytes 900_000 in
        datas := (i, data) :: !datas;
        ignore (Store.Local.put store ~name:(Printf.sprintf "p-%d" i) data)
      done;
      let packs = Catalog.list_packs (Store.Local.catalog store) in
      check "byte packing split" (List.length packs = 2) "expected 2 packs";
      let first = List.nth packs 0 in
      check "first byte pack sealed" first.sealed "first should be sealed";
      check "first pack under 4MiB"
        (first.total_bytes <= 4 * 1024 * 1024)
        "limit";
      let objects = Store.Local.list store in
      List.iter
        (fun (i, data) ->
          let obj =
            List.find
              (fun (o : Catalog.object_info) ->
                o.name = Printf.sprintf "p-%d" i)
              objects
          in
          check_equal
            ("byte pack read " ^ string_of_int i)
            (Store.Local.get store obj.id)
            data)
        !datas;
      check "byte pack fsck clean" (Store.Local.fsck store).ok "fsck")

module Faulty = struct
  type t = {
    inner : Local_blob_store.t;
    mutable put_count : int;
    mutable fail_on_put : int option;
  }

  let create root =
    { inner = Local_blob_store.create root; put_count = 0; fail_on_put = None }

  let put t ~name ~data =
    t.put_count <- t.put_count + 1;
    match t.fail_on_put with
    | Some n when t.put_count >= n ->
        let partial = String.sub data 0 (max 0 (String.length data / 2)) in
        ignore (Local_blob_store.put t.inner ~name ~data:partial);
        Result.Error "injected crash during blob write"
    | _ -> Local_blob_store.put t.inner ~name ~data

  let get t ~location = Local_blob_store.get t.inner ~location
  let delete t ~location = Local_blob_store.delete t.inner ~location
  let exists t ~location = Local_blob_store.exists t.inner ~location
  let list t = Local_blob_store.list t.inner
end

module Faulty_store = Store.Make (Faulty)

let test_crash_recovery () =
  let dir = make_temp_dir "crash" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config ~pack_enabled:false dir in
      let backend = Faulty.create config.blob_dir in
      let store = Faulty_store.create_with config backend in
      ignore (Faulty_store.volume_add store ~id:"vol-crash" ());
      backend.fail_on_put <- Some 2;
      let data = patterned_bytes (17 * 1024 * 1024) "crash-" in
      check_raises "crash put raises" (fun () ->
          ignore (Faulty_store.put store ~name:"broken" data));
      Faulty_store.close store;
      let clean = Store.Local.create config in
      Fun.protect
        ~finally:(fun () -> Store.Local.close clean)
        (fun () ->
          check "no committed object after crash"
            (Store.Local.list clean = [])
            "object leaked";
          let fsck_before = Store.Local.fsck clean in
          check "catalog not corrupt after crash" fsck_before.ok
            (String.concat "; " fsck_before.errors);
          let sandbox_config = { config with blob_dir = config.blob_dir } in
          let debug_backend = Local_blob_store.create sandbox_config.blob_dir in
          let blobs_before = Local_blob_store.list debug_backend in
          check "partial blob left behind"
            (List.length blobs_before >= 2)
            "expected garbage";
          let intents_before =
            Catalog.list_intents (Store.Local.catalog clean)
          in
          check "intent left behind"
            (List.length intents_before = 1)
            "expected one intent";
          let now = Catalog.now () in
          let gc1 = Store.Local.gc ~now ~grace:3600.0 clean in
          check "fresh intent retained" (gc1.intents_removed = 0)
            "unexpired intent removed";
          check "unreferenced chunk removed"
            (Catalog.list_chunks (Store.Local.catalog clean) = [])
            "unreferenced chunk remains";
          let after_gc1 = Local_blob_store.list debug_backend in
          check "recent orphan blob retained during grace"
            (List.length after_gc1 = 1)
            "orphan blob removed during grace";
          let gc2 = Store.Local.gc ~now:(now +. 7200.0) ~grace:3600.0 clean in
          check "expired intent removed" (gc2.intents_removed = 1)
            "intent not removed";
          check "expired orphan blob removed"
            (Local_blob_store.list debug_backend = [])
            "orphan blob not removed";
          check "intents empty after grace"
            (Catalog.list_intents (Store.Local.catalog clean) = [])
            "intents remain";
          let fsck_after = Store.Local.fsck clean in
          check "fsck clean after gc" fsck_after.ok
            (String.concat "; " fsck_after.errors)))

let test_crash_pack_revision () =
  let dir = make_temp_dir "crashpack" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config ~pack_enabled:true dir in
      let backend = Faulty.create config.blob_dir in
      let store = Faulty_store.create_with config backend in
      ignore (Faulty_store.volume_add store ~id:"vol-crashpack" ());
      let obj1 = Faulty_store.put store ~name:"good" (String.make 4000 'g') in
      backend.fail_on_put <- Some 2;
      check_raises "pack crash put raises" (fun () ->
          ignore (Faulty_store.put store ~name:"bad" (String.make 5000 'b')));
      Faulty_store.close store;
      let clean = Store.Local.create config in
      Fun.protect
        ~finally:(fun () -> Store.Local.close clean)
        (fun () ->
          let got = Store.Local.get clean obj1.id in
          check_equal "good object survives pack crash" got
            (String.make 4000 'g');
          check "only good object committed"
            (List.length (Store.Local.list clean) = 1)
            "object count";
          let now = Catalog.now () in
          ignore (Store.Local.gc ~now:(now +. 7200.0) ~grace:3600.0 clean);
          let fsck = Store.Local.fsck clean in
          check "pack crash fsck clean" fsck.ok (String.concat "; " fsck.errors)))

let test_preview_invariant () =
  with_store "preview" (fun _dir _config store ->
      let obj_a = Store.Local.put store ~name:"a" "AAAA-content" in
      let obj_b = Store.Local.put store ~name:"b" "BBBB-preview" in
      let chunk_a =
        List.hd (Catalog.object_chunk_ids (Store.Local.catalog store) obj_a.id)
      in
      let chunk_b =
        List.hd (Catalog.object_chunk_ids (Store.Local.catalog store) obj_b.id)
      in
      check_raises "preview cannot be ordered chunk" (fun () ->
          Catalog.set_preview_ref
            (Store.Local.catalog store)
            ~object_id:obj_a.id ~preview_ref:(Some chunk_a));
      Catalog.set_preview_ref
        (Store.Local.catalog store)
        ~object_id:obj_a.id ~preview_ref:(Some chunk_b);
      check_equal "preview not part of reads"
        (Store.Local.get store obj_a.id)
        "AAAA-content";
      let _, chunks = Store.Local.stat store obj_a.id in
      check "preview not in stat chunks"
        (List.for_all (fun (c : Catalog.chunk) -> c.id <> chunk_b) chunks)
        "preview appeared in chunk list";
      Store.Local.remove store obj_b.id;
      ignore (Store.Local.gc ~grace:0.0 store);
      check "preview chunk kept by gc"
        (Catalog.get_chunk (Store.Local.catalog store) chunk_b <> None)
        "preview chunk collected";
      check "preview fsck clean" (Store.Local.fsck store).ok "fsck")

let test_scrub_corruption () =
  with_store "scrub" (fun _dir _config store ->
      let data = pseudo_random_bytes 2_000_000 in
      let obj = Store.Local.put store ~name:"scrub-me" data in
      let chunk_id =
        List.hd (Catalog.object_chunk_ids (Store.Local.catalog store) obj.id)
      in
      let loc =
        List.hd (Catalog.get_locations (Store.Local.catalog store) chunk_id)
      in
      let backend = Store.Local.backend store in
      let blob =
        match Local_blob_store.get backend ~location:loc.attachment_id with
        | Result.Ok b -> b
        | Result.Error e -> failwith e
      in
      let corrupted = Bytes.of_string blob in
      Bytes.set corrupted
        (Bytes.length corrupted - 1)
        (Char.chr
           (Char.code (Bytes.get corrupted (Bytes.length corrupted - 1)) lxor 1));
      ignore
        (Local_blob_store.put backend ~name:loc.blob_name
           ~data:(Bytes.to_string corrupted));
      let scrub = Store.Local.scrub store in
      check "scrub detects corruption" (scrub.failures <> [])
        "corruption not detected";
      let fsck = Store.Local.fsck store in
      check "fsck detects corruption" (not fsck.ok)
        "corruption not detected by fsck")

let test_restore_and_usage () =
  with_store "usage" (fun _dir _config store ->
      let volume () = List.hd (Store.Local.volumes store) in
      check "initial volume usage zero"
        ((volume ()).used_bytes = 0)
        "used bytes not zero";
      let standalone_data = pseudo_random_bytes 2_000_000 in
      let standalone_obj =
        Store.Local.put store ~name:"standalone" standalone_data
      in
      check "standalone usage grows"
        ((volume ()).used_bytes > 0)
        "used bytes did not grow";
      let chunk_id =
        List.hd
          (Catalog.object_chunk_ids
             (Store.Local.catalog store)
             standalone_obj.id)
      in
      let loc =
        List.hd (Catalog.get_locations (Store.Local.catalog store) chunk_id)
      in
      check "standalone not packed" (loc.pack_id = None) "expected standalone";
      Catalog.mark_location_missing
        (Store.Local.catalog store)
        ~chunk_id ~volume_id:loc.volume_id ~replica_index:loc.replica_index;
      let restored_obj =
        Store.Local.put store ~name:"standalone-again" standalone_data
      in
      check "standalone restore keeps one copy accounted"
        ((volume ()).used_bytes = loc.frame_length)
        "standalone usage double counted";
      check_equal "standalone restore readable"
        (Store.Local.get store restored_obj.id)
        standalone_data;
      Store.Local.remove store standalone_obj.id;
      Store.Local.remove store restored_obj.id;
      ignore (Store.Local.gc ~grace:0.0 store);
      check "standalone gc resets usage"
        ((volume ()).used_bytes = 0)
        "used bytes not reset";
      let packed_data = "small packed content" in
      let packed_obj = Store.Local.put store ~name:"packed" packed_data in
      let packed_chunk =
        List.hd
          (Catalog.object_chunk_ids (Store.Local.catalog store) packed_obj.id)
      in
      let packed_loc =
        List.hd (Catalog.get_locations (Store.Local.catalog store) packed_chunk)
      in
      check "packed location present"
        (packed_loc.pack_id <> None)
        "expected packed location";
      let old_pack = Option.get packed_loc.pack_id in
      Catalog.mark_location_missing
        (Store.Local.catalog store)
        ~chunk_id:packed_chunk ~volume_id:packed_loc.volume_id
        ~replica_index:packed_loc.replica_index;
      let packed_restored =
        Store.Local.put store ~name:"packed-again" packed_data
      in
      let packs = Catalog.list_packs (Store.Local.catalog store) in
      check "old pack removed on restore"
        (List.length packs = 1)
        "stale pack remained";
      check "old pack id gone"
        (List.for_all (fun (p : Catalog.pack) -> p.id <> old_pack) packs)
        "old pack id still present";
      check "one pack member after restore"
        (List.length (Catalog.list_pack_members (Store.Local.catalog store)) = 1)
        "stale pack member remained";
      check_equal "packed restore readable"
        (Store.Local.get store packed_restored.id)
        packed_data;
      check "restore fsck clean" (Store.Local.fsck store).ok
        (String.concat "; " (Store.Local.fsck store).errors);
      ignore (Store.Local.gc ~grace:0.0 store);
      let packs_after = Catalog.list_packs (Store.Local.catalog store) in
      check "pack usage matches blob size"
        ((volume ()).used_bytes
        = List.fold_left
            (fun n (p : Catalog.pack) -> n + p.blob_size)
            0 packs_after)
        "pack usage mismatch";
      Store.Local.remove store packed_obj.id;
      Store.Local.remove store packed_restored.id;
      ignore (Store.Local.gc ~grace:0.0 store);
      check "packed gc resets usage"
        ((volume ()).used_bytes = 0)
        "packed usage not reset";
      let fsck = Store.Local.fsck store in
      check "restore/gc fsck clean" fsck.ok (String.concat "; " fsck.errors))

let shell_quote s = Filename.quote s

let run_cli cli config_path args =
  let out = Filename.temp_file "discstore-cli-out" ".txt" in
  let err = Filename.temp_file "discstore-cli-err" ".txt" in
  let cmd =
    Printf.sprintf "DISCSTORE_MASTER_KEY=%s %s --config %s %s > %s 2> %s"
      (shell_quote (master_key ()))
      (shell_quote cli) (shell_quote config_path)
      (String.concat " " (List.map shell_quote args))
      (shell_quote out) (shell_quote err)
  in
  let code = Sys.command cmd in
  let read path =
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic (in_channel_length ic))
  in
  let stdout = read out in
  let stderr = read err in
  Sys.remove out;
  Sys.remove err;
  (code, stdout, stderr)

let test_cli () =
  let cli =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "../bin/discstore.exe"
  in
  let dir = make_temp_dir "cli" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config_path = Filename.concat dir "config.json" in
      let config_json =
        `Assoc [ ("data_dir", `String (Filename.concat dir "data")) ]
      in
      let oc = open_out config_path in
      output_string oc (Yojson.Basic.to_string config_json);
      close_out oc;
      let source = Filename.concat dir "input.bin" in
      let data =
        patterned_bytes 100_000 "cli-roundtrip-" ^ pseudo_random_bytes 5000
      in
      let oc = open_out_bin source in
      output_string oc data;
      close_out oc;
      let fail_out (code, out, err) =
        fail "cli" (Printf.sprintf "exit=%d stdout=%s stderr=%s" code out err)
      in
      let code, out, err =
        run_cli cli config_path [ "volume"; "add"; "--max-file-bytes"; "abc" ]
      in
      check "cli rejects invalid max-file-bytes"
        (code = 2 && String.contains err 'i' && not (String.contains err 'F'))
        ("exit=" ^ string_of_int code ^ " stderr=" ^ err);
      let code, out, err = run_cli cli config_path [ "gc"; "--grace"; "abc" ] in
      check "cli rejects invalid grace"
        (code = 2 && String.contains err 'i' && not (String.contains err 'F'))
        ("exit=" ^ string_of_int code ^ " stderr=" ^ err);
      let code, out, err =
        run_cli cli config_path [ "volume"; "add"; "vol-cli" ]
      in
      if code <> 0 then fail_out (code, out, err);
      let code, out, err = run_cli cli config_path [ "put"; source ] in
      if code <> 0 then fail_out (code, out, err);
      let id = String.trim out in
      check "cli put id nonempty" (id <> "") "empty id";
      let code, out, err = run_cli cli config_path [ "ls" ] in
      if code <> 0 then fail_out (code, out, err);
      check "cli ls shows object"
        (String.split_on_char '\n' out
        |> List.exists (fun line ->
            String.length line >= String.length id
            && String.sub line 0 (String.length id) = id))
        ("missing id in ls: " ^ out);
      let code, out, err = run_cli cli config_path [ "stat"; id ] in
      if code <> 0 then fail_out (code, out, err);
      check "cli stat contains size" (String.contains out '1') "stat output";
      let out_path = Filename.concat dir "output.bin" in
      let code, out, err = run_cli cli config_path [ "get"; id; out_path ] in
      if code <> 0 then fail_out (code, out, err);
      let ic = open_in_bin out_path in
      let got = really_input_string ic (in_channel_length ic) in
      close_in ic;
      check_equal "cli get byte exact" got data;
      let code, out, err = run_cli cli config_path [ "scrub" ] in
      if code <> 0 then fail_out (code, out, err);
      let code, out, err = run_cli cli config_path [ "rm"; id ] in
      if code <> 0 then fail_out (code, out, err);
      let code, out, err = run_cli cli config_path [ "gc"; "--grace"; "0" ] in
      if code <> 0 then fail_out (code, out, err);
      check "cli gc removed chunk" (String.contains out '1')
        ("gc output: " ^ out);
      let code, out, err = run_cli cli config_path [ "fsck" ] in
      if code <> 0 then fail_out (code, out, err);
      check "cli fsck clean" (String.contains out 'c') ("fsck output: " ^ out))

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec at i = i + m <= n && (String.sub s i m = sub || at (i + 1)) in
  at 0

let test_cli_hardening () =
  let cli =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "../bin/discstore.exe"
  in
  let dir = make_temp_dir "cli-hardening" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let data_dir = Filename.concat dir "data" in
      let config_path = Filename.concat dir "config.json" in
      let oc = open_out config_path in
      output_string oc
        (Yojson.Basic.to_string
           (`Assoc
              [
                ("data_dir", `String data_dir);
                ("thumbnails_enabled", `Bool false);
                ("maintenance_scrub_interval", `Int 3600);
                ("maintenance_gc_interval", `Int 3600);
              ]));
      close_out oc;
      let source = Filename.concat dir "input.bin" in
      let oc = open_out_bin source in
      output_string oc (pseudo_random_bytes 50_000);
      close_out oc;
      let ok label (code, out, err) =
        if code <> 0 then
          fail label (Printf.sprintf "exit=%d stdout=%s stderr=%s" code out err);
        out
      in
      ignore
        (ok "volume add"
           (run_cli cli config_path
              [ "volume"; "add"; "vol-h"; "--guild"; "g1" ]));
      ignore (ok "put" (run_cli cli config_path [ "put"; source ]));
      let catalog_used () =
        let store =
          Store.Local.create
            (Config.default ~data_dir ~master_key:(master_key ()) ())
        in
        Fun.protect
          ~finally:(fun () -> Store.Local.close store)
          (fun () ->
            let volume =
              List.find
                (fun (v : Catalog.volume) -> v.id = "vol-h")
                (Store.Local.volumes store)
            in
            volume.used_bytes)
      in
      let used = catalog_used () in
      check "usage nonzero" (used > 0) "used_bytes";
      let out = ok "usage" (run_cli cli config_path [ "usage" ]) in
      check "usage volume line"
        (contains out (Printf.sprintf "vol-h\tg1\t-\t%d\thealthy" used))
        out;
      check "usage guild line" (contains out (Printf.sprintf "g1\t%d" used)) out;
      check "usage total"
        (contains out (Printf.sprintf "total_used_bytes\t%d" used))
        out;
      let out = ok "volume ls" (run_cli cli config_path [ "volume"; "ls" ]) in
      check "volume ls healthy" (contains out "\thealthy") out;
      let store =
        Store.Local.create
          (Config.default ~data_dir ~master_key:(master_key ()) ())
      in
      Catalog.set_volume_health
        (Store.Local.catalog store)
        ~id:"vol-h" ~health:"unhealthy";
      Store.Local.close store;
      let out = ok "volume ls" (run_cli cli config_path [ "volume"; "ls" ]) in
      check "volume ls unhealthy" (contains out "\tunhealthy") out;
      let code, out, err = run_cli cli config_path [ "maintain" ] in
      ignore (ok "maintain" (code, out, err));
      check "maintain ran scrub" (contains out "scrub\tok") out;
      check "maintain ran gc" (contains out "gc\tok") out;
      check "maintain skipped thumbs" (not (contains out "thumbs")) out;
      check "maintain logs json"
        (String.split_on_char '\n' err
        |> List.exists (fun line ->
            match Yojson.Basic.from_string line with
            | `Assoc fields ->
                List.assoc_opt "event" fields = Some (`String "maintenance_run")
                && List.assoc_opt "task" fields = Some (`String "scrub")
            | _ -> false
            | exception _ -> false))
        err;
      check "maintain state saved"
        (Sys.file_exists (Filename.concat data_dir "maintenance.json"))
        "state file";
      let out = ok "maintain again" (run_cli cli config_path [ "maintain" ]) in
      check "maintain nothing due" (contains out "nothing due") out;
      let out =
        ok "maintain task"
          (run_cli cli config_path [ "maintain"; "--task"; "gc" ])
      in
      check "maintain named task"
        (contains out "gc\tok" && not (contains out "scrub"))
        out;
      let out =
        ok "maintain all" (run_cli cli config_path [ "maintain"; "--all" ])
      in
      check "maintain all thumbs skipped" (contains out "thumbs\tskipped") out;
      let code, _, _ =
        run_cli cli config_path [ "maintain"; "--task"; "nope" ]
      in
      check "maintain rejects unknown task" (code = 2) (string_of_int code))

let test_maintenance_schedule () =
  let config = Config.default ~data_dir:"/nonexistent" () in
  check "maintenance off by default"
    (Maintenance.next_due config [] ~now:100.0 = None
    && Maintenance.due config [] ~now:100.0 = [])
    "defaults must disable maintenance";
  let config =
    {
      config with
      maintenance_scrub_interval = 60.0;
      maintenance_gc_interval = 10.0;
    }
  in
  let state = [ (Maintenance.Scrub, 50.0); (Maintenance.Gc, 105.0) ] in
  check "maintenance due scrub only"
    (Maintenance.due config state ~now:110.0 = [ Maintenance.Scrub ])
    "due";
  check "maintenance next due"
    (Maintenance.next_due config
       [ (Maintenance.Scrub, 100.0); (Maintenance.Gc, 100.0) ]
       ~now:104.0
    = Some 6.0)
    "next_due"

let test_reopen_catalog () =
  let dir = make_temp_dir "reopen" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config dir in
      let data = pseudo_random_bytes 500_000 in
      let obj =
        let store = Store.Local.create config in
        Fun.protect
          ~finally:(fun () -> Store.Local.close store)
          (fun () ->
            ignore (Store.Local.volume_add store ~id:"vol-reopen" ());
            let obj = Store.Local.put store ~name:"persist" data in
            check "wal mode"
              (Catalog.journal_mode (Store.Local.catalog store) = "wal")
              "not WAL";
            obj)
      in
      let store = Store.Local.create config in
      Fun.protect
        ~finally:(fun () -> Store.Local.close store)
        (fun () ->
          let got = Store.Local.get store obj.id in
          check_equal "reopen data" got data;
          let obj2, _ = Store.Local.stat store obj.id in
          check_equal "reopen hash" obj2.whole_hash obj.whole_hash;
          check "reopen fsck clean" (Store.Local.fsck store).ok "fsck"))

let () =
  run "codec" test_codec;
  run "crypto" test_crypto;
  run "chunker" test_chunker;
  run "naming" test_naming;
  run "durability helpers" test_durability_helpers;
  run "roundtrips" test_roundtrips;
  run "dedup and rm" test_dedup_and_rm;
  run "packing count" test_packing_count;
  run "packing bytes" test_packing_bytes;
  run "crash recovery" test_crash_recovery;
  run "crash pack revision" test_crash_pack_revision;
  run "preview invariant" test_preview_invariant;
  run "scrub corruption" test_scrub_corruption;
  run "restore and usage" test_restore_and_usage;
  run "reopen catalog" test_reopen_catalog;
  run "cli" test_cli;
  run "cli hardening" test_cli_hardening;
  run "maintenance schedule" test_maintenance_schedule;
  if !failures = [] then Printf.printf "all %d tests passed\n" !tests_run
  else begin
    List.rev !failures |> List.iter (fun f -> Printf.eprintf "FAIL: %s\n" f);
    Printf.eprintf "%d/%d tests failed\n" (List.length !failures) !tests_run;
    exit 1
  end
