open Discstore
open Discstore_discord

let failures = ref []
let tests_run = ref 0
let fail name msg = failures := (name ^ ": " ^ msg) :: !failures
let check name condition msg = if not condition then fail name msg

let check_equal name a b =
  if a <> b then fail name (Printf.sprintf "expected %S, got %S" b a)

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
  if Sys.file_exists "/tmp/opencode" then "/tmp/opencode"
  else Filename.get_temp_dir_name ()

let make_temp_dir label =
  let dir =
    Filename.concat temp_root
      ("discstore-durability-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key =
  "00112233445566778899aabbccddeeff00112233445566778899aabbccddeeff"

let random_state = ref 0x123456789abcdefL

let pseudo_random_bytes len =
  let out = Bytes.create len in
  let x = ref !random_state in
  for i = 0 to len - 1 do
    x := Int64.logxor !x (Int64.shift_left !x 13);
    x := Int64.logxor !x (Int64.shift_right_logical !x 7);
    x := Int64.logxor !x (Int64.shift_left !x 17);
    random_state := !x;
    Bytes.set out i (Char.chr (Int64.to_int (Int64.logand !x 0xffL)))
  done;
  Bytes.unsafe_to_string out

let make_config dir endpoint =
  let base = Config.default ~data_dir:dir ~master_key () in
  {
    base with
    backend = "discord";
    discord_endpoint = Some endpoint;
    discord_timeout = 5.0;
    discord_url_refresh_margin = 300.0;
    discord_batch_size = 10;
    pack_max_objects = 64;
    pack_max_bytes = 4 * 1024 * 1024;
    pack_max_object_bytes = 1024;
    discord_channels = [ "chan1" ];
    discord_guild_id = "guild1";
  }

let with_fake f =
  Unix.putenv Config.master_key_env master_key;
  Unix.putenv "DISCORD_TOKEN" "test-token";
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let fake = Fake_discord.start ~sw ~net ~clock in
  f ~sw ~net ~clock fake

let create_store ~sw ~net ~clock config =
  Discstore_discord.Backend_factory.create ~sw ~net ~clock config

let remove_catalog config =
  let remove path = if Sys.file_exists path then Sys.remove path in
  remove config.Config.catalog_path;
  remove (config.catalog_path ^ "-wal");
  remove (config.catalog_path ^ "-shm")

let find_attachment_content fake message_id filename =
  let message =
    match Hashtbl.find_opt fake.Fake_discord.messages message_id with
    | Some message -> message
    | None -> failwith ("missing fake message " ^ message_id)
  in
  match
    List.find_opt
      (fun (attachment : Fake_discord.attachment) ->
        attachment.filename = filename)
      message.attachments
  with
  | Some attachment -> attachment.content
  | None -> failwith ("missing fake attachment " ^ filename)

let test_manifest_rebuild () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let dir = make_temp_dir "rebuild" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config dir (Fake_discord.endpoint fake) in
      let objects = ref [] in
      let store = create_store ~sw ~net ~clock config in
      Fun.protect
        ~finally:(fun () -> Backend.close store)
        (fun () ->
          ignore
            (Backend.volume_add store ~id:"vol1" ~guild_id:"guild1"
               ~channel_id:"chan1" ~max_file_bytes:100_000 ());
          let put name data =
            let obj = Backend.put store ~name data in
            objects := (name, obj.id, data) :: !objects
          in
          let single_data = pseudo_random_bytes 8_000 in
          put "single.bin" single_data;
          put "single-copy.bin" single_data;
          put "empty.bin" "";
          put "multi.bin" (pseudo_random_bytes 95_000);
          put "small-a" "small packed object a";
          put "small-b" "small packed object b";
          put "small-c" "small packed object c";
          let manifests =
            Catalog.list_manifests (Backend.catalog store)
          in
          check "manifest written per object" (List.length manifests = 7)
            (Printf.sprintf "got %d" (List.length manifests));
          let packs = Catalog.list_packs (Backend.catalog store) in
          check "packed objects share one pack" (List.length packs = 1)
            (Printf.sprintf "got %d packs" (List.length packs)));
      remove_catalog config;
      let store = create_store ~sw ~net ~clock config in
      Fun.protect
        ~finally:(fun () -> Backend.close store)
        (fun () ->
          let report = Backend.rebuild store in
          check "rebuild has no errors" (report.errors = [])
            (String.concat "; " report.errors);
          check "rebuild objects" (report.objects = 7)
            (string_of_int report.objects);
          check "rebuild manifests" (report.manifests = 7)
            (string_of_int report.manifests);
          check "rebuild packs" (report.packs = 1)
            (string_of_int report.packs);
          List.iter
            (fun (name, id, data) ->
              try
                check_equal ("rebuilt get " ^ name) (Backend.get store id) data
              with exn ->
                let obj, chunks = Backend.stat store id in
                let lens =
                  List.map
                    (fun (c : Catalog.chunk) -> c.plaintext_size)
                    chunks
                in
                fail "rebuilt get" (Printf.sprintf "%s: %s size=%d sum=%d" name
                  (Printexc.to_string exn) obj.size
                  (List.fold_left ( + ) 0 lens)))
            !objects;
          let fsck = Backend.fsck store in
          check "rebuilt fsck clean" fsck.ok (String.concat "; " fsck.errors);
          let counts () =
            let catalog = Backend.catalog store in
            ( List.length (Catalog.list_objects catalog),
              List.length (Catalog.list_chunks catalog),
              List.length (Catalog.list_locations catalog),
              List.length (Catalog.list_packs catalog),
              List.length (Catalog.list_pack_members catalog),
              List.length (Catalog.list_manifests catalog) )
          in
          let before = counts () in
          let report2 = Backend.rebuild store in
          check "second rebuild has no errors" (report2.errors = [])
            (String.concat "; " report2.errors);
          check "rebuild idempotent rows" (counts () = before)
            "row counts changed on second rebuild";
          List.iter
            (fun (name, id, data) ->
              check_equal ("second rebuilt get " ^ name)
                (Backend.get store id) data)
            !objects))

let test_scrub_repair () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let dir = make_temp_dir "repair" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config dir (Fake_discord.endpoint fake) in
      let store = create_store ~sw ~net ~clock config in
      Fun.protect
        ~finally:(fun () -> Backend.close store)
        (fun () ->
          ignore
            (Backend.volume_add store ~id:"vol1" ~guild_id:"guild1"
               ~channel_id:"chan1" ~max_file_bytes:100_000 ());
          let replica_data = pseudo_random_bytes 8_000 in
          let obj = Backend.put store ~name:"replicated.bin" replica_data in
          let chunk =
            List.hd
              (Catalog.object_chunks (Backend.catalog store) obj.id)
          in
          let primary =
            List.hd (Catalog.get_locations (Backend.catalog store) chunk.id)
          in
          let primary_parsed =
            Option.get (Location.parse primary.attachment_id)
          in
          let content =
            find_attachment_content fake primary_parsed.message_id
              primary.blob_name
          in
          let replica_backend =
            Discord_backend.create ~endpoint:(Fake_discord.endpoint fake)
              ~token:"test-token" ~channel_id:"chan2" ~pooling:false
              ~backoff_base:0.001 ~backoff_max:0.005 ~jitter:0.0
              ~global_rps:1000 ~sw ~net ~clock ()
          in
          let replica_location =
            match
              Discord_backend.put_result replica_backend ~name:primary.blob_name
                ~data:content
            with
            | Ok location -> location
            | Error error ->
                failwith (Discord_backend.error_to_string error)
          in
          let replica_parsed =
            Option.get (Location.parse replica_location)
          in
          Catalog.insert_location (Backend.catalog store)
            {
              Catalog.chunk_id = chunk.id;
              volume_id = primary.volume_id;
              channel_id = "chan2";
              message_id = replica_parsed.message_id;
              attachment_id = replica_location;
              replica_index = 1;
              verified_at = Some (Catalog.now ());
              state = "present";
              blob_name = primary.blob_name;
              pack_id = None;
              frame_offset = 0;
              frame_length = String.length content;
            };
          Fake_discord.delete_message fake primary_parsed.message_id;
          let scrub = Backend.scrub store in
          check "scrub detects deleted location"
            (List.exists
               (fun (chunk_id, _) -> chunk_id = chunk.id)
               scrub.failures)
            "deleted chunk not reported";
          let repaired = Backend.repair store in
          check "repair reports repaired"
            (List.length repaired.repaired = 1 && repaired.unrecoverable = [])
            (Printf.sprintf "repaired=%d unrecoverable=%d"
               (List.length repaired.repaired)
               (List.length repaired.unrecoverable));
          check_equal "repaired object readable"
            (Backend.get store obj.id) replica_data;
          let locations =
            Catalog.get_locations (Backend.catalog store) chunk.id
          in
          check "primary repaired present"
            (List.exists
               (fun (loc : Catalog.location) ->
                 loc.replica_index = 0 && loc.state = "present")
               locations)
            "primary still missing";
          let lost_data = pseudo_random_bytes 8_000 in
          let lost = Backend.put store ~name:"unrecoverable.bin" lost_data in
          let lost_chunk =
            List.hd
              (Catalog.object_chunks (Backend.catalog store) lost.id)
          in
          let lost_location =
            List.hd
              (Catalog.get_locations (Backend.catalog store) lost_chunk.id)
          in
          let lost_parsed =
            Option.get
              (Location.parse lost_location.attachment_id)
          in
          Fake_discord.delete_message fake lost_parsed.message_id;
          let scrub2 = Backend.scrub store in
          check "scrub detects unrecoverable"
            (List.exists
               (fun (chunk_id, _) -> chunk_id = lost_chunk.id)
               scrub2.failures)
            "lost chunk not reported";
          let repair2 = Backend.repair store in
          check "unrecoverable reported"
            (List.exists
               (fun (chunk_id, _) -> chunk_id = lost_chunk.id)
               repair2.unrecoverable)
            "lost chunk not unrecoverable";
          let failed =
            try
              ignore (Backend.get store lost.id);
              false
            with Store.Error _ -> true
          in
          check "unrecoverable object cannot be read" failed
            "unexpected success"))

let test_orphan_gc () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let dir = make_temp_dir "orphan" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config dir (Fake_discord.endpoint fake) in
      let store = create_store ~sw ~net ~clock config in
      Fun.protect
        ~finally:(fun () -> Backend.close store)
        (fun () ->
          ignore
            (Backend.volume_add store ~id:"vol1" ~guild_id:"guild1"
               ~channel_id:"chan1" ~max_file_bytes:100_000 ());
          let live_data = pseudo_random_bytes 8_000 in
          let live = Backend.put store ~name:"live.bin" live_data in
          ignore (Backend.put store ~name:"pack-a" "packed a");
          ignore (Backend.put store ~name:"pack-b" "packed b");
          let live_chunk =
            List.hd (Catalog.object_chunks (Backend.catalog store) live.id)
          in
          let live_location =
            List.hd (Catalog.get_locations (Backend.catalog store) live_chunk.id)
          in
          let direct_backend =
            Discord_backend.create ~endpoint:(Fake_discord.endpoint fake)
              ~token:"test-token" ~channel_id:"chan1" ~pooling:false
              ~backoff_base:0.001 ~backoff_max:0.005 ~jitter:0.0
              ~global_rps:1000 ~sw ~net ~clock ()
          in
          let orphan_name =
            Naming.encode
              {
                Naming.kind = Naming.Chunk;
                hash = Crypto.blake2b_256 "orphan-only";
                sequence = 0;
                codec = "s";
                flags = 0;
              }
          in
          let orphan_location =
            match
              Discord_backend.put_result direct_backend ~name:orphan_name
                ~data:"orphan payload"
            with
            | Ok location -> location
            | Error error -> failwith (Discord_backend.error_to_string error)
          in
          let orphan_message =
            Option.get (Location.parse orphan_location)
          in
          let mixed_orphan_name =
            Naming.encode
              {
                Naming.kind = Naming.Chunk;
                hash = Crypto.blake2b_256 "mixed-orphan";
                sequence = 0;
                codec = "s";
                flags = 0;
              }
          in
          let mixed_locations =
            match
              Discord_backend.put_batch_result direct_backend
                [
                  (live_location.blob_name, "referenced-looking");
                  (mixed_orphan_name, "orphan in mixed message");
                ]
            with
            | Ok locations -> locations
            | Error error -> failwith (Discord_backend.error_to_string error)
          in
          let mixed_message =
            Option.get
              (Location.parse (List.hd mixed_locations))
          in
          let now = Eio.Time.now clock +. 1.0 in
          let report = Backend.gc ~now ~grace:0.0 store in
          check "orphan gc removed messages" (report.messages_removed > 0)
            "no messages removed";
          let deleted id =
            match Hashtbl.find_opt fake.Fake_discord.messages id with
            | None -> true
            | Some message -> message.Fake_discord.deleted
          in
          check "orphan-only message deleted"
            (deleted orphan_message.message_id)
            "orphan-only message remains";
          check "mixed message kept"
            (not (deleted mixed_message.message_id))
            "mixed message was deleted";
          check_equal "live object survives gc"
            (Backend.get store live.id) live_data))

let () =
  run "manifest_rebuild" test_manifest_rebuild;
  run "scrub_repair" test_scrub_repair;
  run "orphan_gc" test_orphan_gc;
  if !failures <> [] then begin
    List.rev !failures
    |> List.iter (fun message -> Printf.eprintf "FAIL: %s\n" message);
    Printf.eprintf "%d check(s) failed\n" (List.length !failures);
    exit 1
  end
  else Printf.printf "%d durability tests passed\n" !tests_run
