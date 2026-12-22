open Discstore
open Discstore_discord

let failures = ref []
let tests_run = ref 0
let fail name msg = failures := (name ^ ": " ^ msg) :: !failures
let check name condition msg = if not condition then fail name msg

let check_equal name a b =
  if a <> b then fail name (Printf.sprintf "expected %S, got %S" b a)

let check_int name actual expected =
  if actual <> expected then
    fail name (Printf.sprintf "expected %d, got %d" expected actual)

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
      ("discstore-replication-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key =
  "00112233445566778899aabbccddeeff00112233445566778899aabbccddeeff"

let random_state = ref 0x2468ace13579bdfL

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

let make_config ?(replication = true) dir endpoint =
  let base = Config.default ~data_dir:dir ~master_key () in
  {
    base with
    backend = "discord";
    discord_endpoint = Some endpoint;
    discord_timeout = 5.0;
    discord_batch_size = 10;
    pack_max_objects = 64;
    pack_max_bytes = 4 * 1024 * 1024;
    pack_max_object_bytes = 1024;
    discord_channels = [ "chan1" ];
    discord_guild_id = "guild1";
    replication_enabled = replication;
    replica_channel_id = (if replication then Some "chan2" else None);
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

let with_store ?replication label f =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let dir = make_temp_dir label in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config ?replication dir (Fake_discord.endpoint fake) in
      let store = Backend_factory.create ~sw ~net ~clock config in
      Fun.protect
        ~finally:(fun () -> Backend.close store)
        (fun () ->
          ignore
            (Backend.volume_add store ~id:"vol1" ~guild_id:"guild1"
               ~channel_id:"chan1" ~max_file_bytes:100_000 ());
          f ~sw ~net ~clock ~config fake store))

let locations store chunk_id =
  Catalog.get_locations (Backend.catalog store) chunk_id

let object_chunks store (obj : Catalog.object_info) =
  Catalog.object_chunks (Backend.catalog store) obj.id

let location_with_index store chunk_id index =
  List.find_opt
    (fun (loc : Catalog.location) -> loc.replica_index = index)
    (locations store chunk_id)

let delete_location fake (loc : Catalog.location) =
  match Location.parse loc.attachment_id with
  | Some parsed -> Fake_discord.delete_message fake parsed.message_id
  | None -> failwith ("unparseable location " ^ loc.attachment_id)

let live_messages_in fake channel_id =
  Hashtbl.fold
    (fun _ (message : Fake_discord.message) count ->
      if message.channel_id = channel_id && not message.deleted then count + 1
      else count)
    fake.Fake_discord.messages 0

let test_disabled_by_default () =
  check "default config has replication off"
    (not (Config.default ()).replication_enabled)
    "replication_enabled defaults to true";
  with_store ~replication:false "off"
  @@ fun ~sw:_ ~net:_ ~clock:_ ~config:_ fake store ->
  let big = Backend.put store ~name:"big.bin" (pseudo_random_bytes 8_000) in
  let small = Backend.put store ~name:"small.txt" "small packed object" in
  List.iter
    (fun obj ->
      List.iter
        (fun (chunk : Catalog.chunk) ->
          match locations store chunk.id with
          | [ loc ] ->
              check "single location is primary" (loc.replica_index = 0)
                (Printf.sprintf "replica_index %d" loc.replica_index)
          | locs ->
              fail "single location"
                (Printf.sprintf "got %d locations" (List.length locs)))
        (object_chunks store obj))
    [ big; small ];
  check "no replica volume created"
    (List.length (Backend.volumes store) = 1)
    "unexpected volume";
  check "nothing written to replica channel"
    (live_messages_in fake "chan2" = 0)
    "chan2 has messages"

let test_standalone_replica () =
  with_store "standalone" @@ fun ~sw:_ ~net:_ ~clock:_ ~config:_ fake store ->
  let data = pseudo_random_bytes 8_000 in
  let obj = Backend.put store ~name:"replicated.bin" data in
  let chunk = List.hd (object_chunks store obj) in
  let primary = Option.get (location_with_index store chunk.id 0) in
  (match location_with_index store chunk.id 1 with
  | None -> fail "replica location" "no replica_index 1 row"
  | Some replica ->
      check_equal "replica state" replica.state "present";
      check_equal "replica channel" replica.channel_id "chan2";
      check "replica on another volume"
        (replica.volume_id <> primary.volume_id)
        "same volume";
      check "replica message recorded" (replica.message_id <> "")
        "empty message_id";
      let volume =
        Option.get
          (Catalog.get_volume (Backend.catalog store) replica.volume_id)
      in
      check_equal "replica volume guild" volume.guild_id "guild1";
      check "replica bytes counted"
        (volume.used_bytes = replica.frame_length)
        (Printf.sprintf "used %d frame %d" volume.used_bytes
           replica.frame_length));
  let manifest =
    List.find
      (fun (m : Catalog.manifest) -> m.object_id = obj.id)
      (Catalog.list_manifests (Backend.catalog store))
  in
  let manifest_content =
    match Location.parse manifest.attachment_id with
    | Some parsed ->
        let message =
          Hashtbl.find fake.Fake_discord.messages parsed.message_id
        in
        (List.hd message.attachments).content
    | None -> ""
  in
  check "manifest lists replica"
    (match Manifest.of_json manifest_content with
    | Ok m ->
        List.exists
          (fun (c : Manifest.chunk) ->
            List.exists
              (fun (l : Manifest.location) -> l.replica_index = 1)
              c.locations)
          m.chunks
    | Error _ -> false)
    "no replica_index 1 in manifest";
  delete_location fake primary;
  let scrub = Backend.scrub store in
  check "scrub detects missing primary"
    (List.exists (fun (id, _) -> id = chunk.id) scrub.failures)
    "not reported";
  check_equal "primary marked missing"
    (Option.get (location_with_index store chunk.id 0)).state "missing";
  let repair = Backend.repair store in
  check "repair restores primary"
    (repair.repaired = [ (chunk.id, 0) ] && repair.unrecoverable = [])
    (Printf.sprintf "repaired=%d unrecoverable=%d"
       (List.length repair.repaired)
       (List.length repair.unrecoverable));
  let restored = Option.get (location_with_index store chunk.id 0) in
  check_equal "restored primary present" restored.state "present";
  check_equal "restored primary in primary channel" restored.channel_id "chan1";
  check_equal "object readable after repair" (Backend.get store obj.id) data;
  let lost = Backend.put store ~name:"lost.bin" (pseudo_random_bytes 8_000) in
  let lost_chunk = List.hd (object_chunks store lost) in
  List.iter (delete_location fake) (locations store lost_chunk.id);
  ignore (Backend.scrub store);
  let repair2 = Backend.repair store in
  check "both copies gone is unrecoverable"
    (List.exists (fun (id, _) -> id = lost_chunk.id) repair2.unrecoverable)
    "not reported unrecoverable"

let test_replica_write_failure () =
  with_store "failure" @@ fun ~sw:_ ~net:_ ~clock:_ ~config:_ fake store ->
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan2/messages"
        then
          Respond
            {
              status = 403;
              body = {|{"message":"Missing Access","code":50001}|};
              headers = [ ("content-type", "application/json") ];
            }
        else Continue);
  let data = pseudo_random_bytes 8_000 in
  let obj = Backend.put store ~name:"partial.bin" data in
  let small =
    Backend.put store ~name:"partial-small" "packed while chan2 down"
  in
  check_equal "object committed" obj.state "committed";
  check_equal "object readable from primary" (Backend.get store obj.id) data;
  check_equal "packed object readable"
    (Backend.get store small.id)
    "packed while chan2 down";
  let chunk = List.hd (object_chunks store obj) in
  let small_chunk = List.hd (object_chunks store small) in
  List.iter
    (fun (chunk_id, label) ->
      match location_with_index store chunk_id 1 with
      | Some replica ->
          check_equal (label ^ " replica missing") replica.state "missing"
      | None -> fail (label ^ " replica row") "not recorded")
    [ (chunk.id, "standalone"); (small_chunk.id, "packed") ];
  check "primary volume stays healthy"
    (match Catalog.get_volume (Backend.catalog store) "vol1" with
    | Some volume -> volume.health = "healthy"
    | None -> false)
    "vol1 marked unhealthy";
  let scrub = Backend.scrub store in
  check "missing replica is not a scrub failure" (scrub.failures = [])
    (Printf.sprintf "%d failures" (List.length scrub.failures));
  fake.Fake_discord.intercept <- None;
  let repair = Backend.repair store in
  check "replicas repaired"
    (List.length repair.repaired = 2 && repair.unrecoverable = [])
    (Printf.sprintf "repaired=%d unrecoverable=%d"
       (List.length repair.repaired)
       (List.length repair.unrecoverable));
  List.iter
    (fun chunk_id ->
      match location_with_index store chunk_id 1 with
      | Some replica ->
          check_equal "repaired replica present" replica.state "present";
          check_equal "repaired replica channel" replica.channel_id "chan2"
      | None -> fail "repaired replica" "row vanished")
    [ chunk.id; small_chunk.id ];
  delete_location fake (Option.get (location_with_index store chunk.id 0));
  ignore (Backend.scrub store);
  check_equal "readable from repaired replica" (Backend.get store obj.id) data

let test_packed_replica () =
  with_store "packed" @@ fun ~sw:_ ~net:_ ~clock:_ ~config:_ fake store ->
  let contents = [ "small packed a"; "small packed b"; "small packed c" ] in
  let objects =
    List.mapi
      (fun i data ->
        (Backend.put store ~name:(Printf.sprintf "s%d" i) data, data))
      contents
  in
  let chunks =
    List.map (fun (obj, _) -> List.hd (object_chunks store obj)) objects
  in
  let replicas =
    List.map
      (fun (chunk : Catalog.chunk) ->
        match location_with_index store chunk.id 1 with
        | Some loc -> loc
        | None -> failwith "packed chunk has no replica")
      chunks
  in
  List.iter
    (fun (loc : Catalog.location) ->
      check_equal "pack replica present" loc.state "present";
      check_equal "pack replica channel" loc.channel_id "chan2";
      check "pack replica keeps pack id" (loc.pack_id <> None) "no pack id")
    replicas;
  check "replica pack rows share one blob"
    (List.length
       (List.sort_uniq compare
          (List.map (fun (l : Catalog.location) -> l.attachment_id) replicas))
    = 1)
    "replica rows point at different blobs";
  let primary = Option.get (location_with_index store (List.hd chunks).id 0) in
  delete_location fake primary;
  ignore (Backend.scrub store);
  let repair = Backend.repair store in
  check "packed primaries repaired"
    (List.length repair.repaired = 3 && repair.unrecoverable = [])
    (Printf.sprintf "repaired=%d unrecoverable=%d"
       (List.length repair.repaired)
       (List.length repair.unrecoverable));
  List.iter
    (fun ((obj : Catalog.object_info), data) ->
      check_equal "packed object readable" (Backend.get store obj.id) data)
    objects;
  List.iter
    (fun (chunk : Catalog.chunk) ->
      check "replica row untouched by primary repair"
        (match location_with_index store chunk.id 1 with
        | Some loc -> loc.state = "present" && loc.pack_id <> None
        | None -> false)
        "replica changed")
    chunks

let test_rebuild_with_replicas () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let dir = make_temp_dir "rebuild" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config = make_config dir (Fake_discord.endpoint fake) in
      let objects = ref [] in
      let store = Backend_factory.create ~sw ~net ~clock config in
      Fun.protect
        ~finally:(fun () -> Backend.close store)
        (fun () ->
          ignore
            (Backend.volume_add store ~id:"vol1" ~guild_id:"guild1"
               ~channel_id:"chan1" ~max_file_bytes:100_000 ());
          List.iter
            (fun (name, data) ->
              objects := (Backend.put store ~name data, data) :: !objects)
            [
              ("big.bin", pseudo_random_bytes 8_000);
              ("small-a", "packed small a");
              ("small-b", "packed small b");
            ]);
      let remove path = if Sys.file_exists path then Sys.remove path in
      remove config.catalog_path;
      remove (config.catalog_path ^ "-wal");
      remove (config.catalog_path ^ "-shm");
      let store = Backend_factory.create ~sw ~net ~clock config in
      Fun.protect
        ~finally:(fun () -> Backend.close store)
        (fun () ->
          let report = Backend.rebuild store in
          check "rebuild has no errors" (report.errors = [])
            (String.concat "; " report.errors);
          List.iter
            (fun ((obj : Catalog.object_info), data) ->
              check_equal "rebuilt object readable" (Backend.get store obj.id)
                data;
              List.iter
                (fun (chunk : Catalog.chunk) ->
                  let channel index =
                    match location_with_index store chunk.id index with
                    | Some loc -> loc.channel_id
                    | None -> "none"
                  in
                  check_equal "rebuilt primary channel" (channel 0) "chan1";
                  check_equal "rebuilt replica channel" (channel 1) "chan2")
                (object_chunks store obj))
            !objects;
          let primary_pack =
            List.map
              (fun (pack : Catalog.pack) ->
                match Location.parse pack.blob_location with
                | Some parsed -> parsed.channel_id
                | None -> "")
              (Catalog.list_packs (Backend.catalog store))
          in
          check "rebuilt pack row is the primary copy"
            (primary_pack = [ "chan1" ])
            (String.concat "," primary_pack)))

let replica_volume_used store =
  match
    List.find_opt
      (fun (volume : Catalog.volume) -> volume.channel_id = "chan2")
      (Backend.volumes store)
  with
  | Some volume -> volume.used_bytes
  | None -> -1

let test_missing_replica_usage () =
  with_store "usage" @@ fun ~sw:_ ~net:_ ~clock:_ ~config:_ fake store ->
  let fail_replica () =
    fake.Fake_discord.intercept <-
      Some
        (fun info ->
          if
            info.Fake_discord.method_ = "POST"
            && info.path = "/channels/chan2/messages"
          then
            Respond
              {
                status = 403;
                body = {|{"message":"Missing Access","code":50001}|};
                headers = [ ("content-type", "application/json") ];
              }
          else Continue)
  in
  fail_replica ();
  let uncharged =
    Backend.put store ~name:"uncharged.bin" (pseudo_random_bytes 8_000)
  in
  check_int "failed replica not counted" (replica_volume_used store) 0;
  Backend.remove store uncharged.id;
  ignore (Backend.gc ~grace:0.0 store);
  check_int "removing never-uploaded replica keeps usage at zero"
    (replica_volume_used store)
    0;
  fake.Fake_discord.intercept <- None;
  let charged =
    Backend.put store ~name:"charged.bin" (pseudo_random_bytes 8_000)
  in
  let charged_chunk = List.hd (object_chunks store charged) in
  let charged_bytes = replica_volume_used store in
  check_int "uploaded replica counted" charged_bytes charged_chunk.stored_size;
  fail_replica ();
  let repaired_obj =
    Backend.put store ~name:"repaired.bin" (pseudo_random_bytes 8_000)
  in
  let repaired_chunk = List.hd (object_chunks store repaired_obj) in
  check_int "second failed replica not counted"
    (replica_volume_used store)
    charged_bytes;
  fake.Fake_discord.intercept <- None;
  let repair = Backend.repair store in
  check "usage replica repaired"
    (repair.repaired = [ (repaired_chunk.id, 1) ] && repair.unrecoverable = [])
    (Printf.sprintf "repaired=%d unrecoverable=%d"
       (List.length repair.repaired)
       (List.length repair.unrecoverable));
  let total = charged_bytes + repaired_chunk.stored_size in
  check_int "repair counts filled replica bytes"
    (replica_volume_used store)
    total;
  Backend.remove store repaired_obj.id;
  ignore (Backend.gc ~grace:0.0 store);
  check_int "removing filled replica frees its bytes"
    (replica_volume_used store)
    charged_bytes

let () =
  run "disabled_by_default" test_disabled_by_default;
  run "standalone_replica" test_standalone_replica;
  run "replica_write_failure" test_replica_write_failure;
  run "packed_replica" test_packed_replica;
  run "missing_replica_usage" test_missing_replica_usage;
  run "rebuild_with_replicas" test_rebuild_with_replicas;
  if !failures <> [] then begin
    List.rev !failures
    |> List.iter (fun message -> Printf.eprintf "FAIL: %s\n" message);
    Printf.eprintf "%d check(s) failed\n" (List.length !failures);
    exit 1
  end
  else Printf.printf "%d replication tests passed\n" !tests_run
