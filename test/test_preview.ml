open Discstore

let failures = ref []
let tests_run = ref 0
let skipped = ref 0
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
      ("discstore-preview-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key () =
  match Sys.getenv_opt "DISCSTORE_MASTER_KEY" with
  | Some key -> key
  | None -> failwith "DISCSTORE_MASTER_KEY must be set for tests"

let make_config ?(thumbnails_enabled = true)
    ?(thumbnail_max_source_bytes = 64 * 1024 * 1024) dir =
  let base = Config.default ~data_dir:dir ~master_key:(master_key ()) () in
  { base with thumbnails_enabled; thumbnail_max_source_bytes }

let hex s =
  match Crypto.hex_decode s with
  | Result.Ok data -> data
  | Result.Error message -> failwith ("bad fixture hex: " ^ message)

let png_fixture =
  hex
    "89504e470d0a1a0a0000000d49484452000000040000000301030000008e3a3c85000000206348524d00007a26000080840000fa00000080e8000075300000ea6000003a98000017709cba513c00000003504c5445ffa500ca92419b0000000774494d4507ea0c15010431ed4c77e10000002574455874646174653a63726561746500323032362d31322d32315430313a30343a34392b30303a3030d04532450000002574455874646174653a6d6f6469667900323032362d31322d32315430313a30343a34392b30303a3030a1188af90000002874455874646174653a74696d657374616d7000323032362d31322d32315430313a30343a34392b30303a3030f60dab260000000b4944415408d763600001000006000166f4c96c0000000049454e44ae426082"

let jpeg_fixture =
  hex
    "ffd8ffe000104a46494600010100000100010000ffdb00430006040506050406060506070706080a100a0a09090a140e0f0c1017141818171416161a1d251f1a1b231c1616202c20232627292a29191f2d302d283025282928ffdb0043010707070a080a130a0a13281a161a2828282828282828282828282828282828282828282828282828282828282828282828282828282828282828282828282828ffc00011080003000403012200021101031101ffc4001500010100000000000000000000000000000006ffc40014100100000000000000000000000000000000ffc40014010100000000000000000000000000000007ffc40014110100000000000000000000000000000000ffda000c03010002110311003f00bc001e427fffd9"

let find_substring s sub start =
  let n = String.length s and m = String.length sub in
  let rec at i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else at (i + 1)
  in
  at start

let webp_magic data =
  String.length data >= 12
  && String.sub data 0 4 = "RIFF"
  && String.sub data 8 4 = "WEBP"

let with_backend ?thumbnails_enabled ?thumbnail_max_source_bytes label f =
  let dir = make_temp_dir label in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config =
        make_config ?thumbnails_enabled ?thumbnail_max_source_bytes dir
      in
      let backend = Backend.create_local config in
      Fun.protect
        ~finally:(fun () -> Backend.close backend)
        (fun () ->
          ignore (Backend.volume_add backend ~id:"vol-test" ());
          f dir config backend))

let check_generated label backend (obj : Catalog.object_info) data =
  let catalog = Backend.catalog backend in
  let chunk_id =
    match obj.Catalog.preview_ref with
    | Some chunk_id -> chunk_id
    | None ->
        fail label "no preview generated on put";
        ""
  in
  let stored_obj =
    match Catalog.get_object catalog obj.Catalog.id with
    | Some stored -> stored
    | None ->
        fail label "object disappeared";
        obj
  in
  check_equal (label ^ " ref")
    (Option.value ~default:"" stored_obj.preview_ref)
    chunk_id;
  check
    (label ^ " not in ordered chunks")
    (List.for_all
       (fun id -> id <> chunk_id)
       (Catalog.object_chunk_ids catalog obj.Catalog.id))
    "preview in object chunk list";
  check_equal (label ^ " no chunk refs")
    (string_of_int (Catalog.chunk_ref_count catalog chunk_id))
    "0";
  check
    (label ^ " preview readable")
    (match Backend.get_preview backend obj.Catalog.id with
    | Some preview -> webp_magic preview
    | None -> false)
    "missing or non-webp preview";
  check_equal
    (label ^ " object readable")
    (Backend.get backend obj.Catalog.id)
    data;
  (match Catalog.get_chunk catalog chunk_id with
  | Some chunk ->
      let locations = Catalog.get_locations catalog chunk_id in
      check (label ^ " has location") (locations <> []) "no location";
      check
        (label ^ " replica index zero")
        (List.for_all
           (fun (loc : Catalog.location) -> loc.replica_index = 0)
           locations)
        "preview replicated";
      check (label ^ " derived flag")
        (chunk.flags land 1 = 1)
        "preview chunk not marked derived"
  | None -> fail label "preview chunk missing");
  let _, chunks = Backend.stat backend obj.Catalog.id in
  check
    (label ^ " not in stat chunks")
    (List.for_all (fun (c : Catalog.chunk) -> c.id <> chunk_id) chunks)
    "preview in stat chunks"

let preview_ref backend id =
  match Catalog.get_object (Backend.catalog backend) id with
  | Some obj -> obj.Catalog.preview_ref
  | None -> failwith ("object missing: " ^ id)

let test_image_fixtures () =
  with_backend "image" (fun _dir config backend ->
      ignore config;
      let png = Backend.put backend ~name:"tiny.png" png_fixture in
      check_generated "png preview" backend png png_fixture;
      let jpeg = Backend.put backend ~name:"tiny.jpg" jpeg_fixture in
      check_generated "jpeg preview" backend jpeg jpeg_fixture)

let test_corrupt_and_non_image () =
  with_backend "corrupt" (fun _dir _config backend ->
      let bad = Backend.put backend ~name:"broken.png" "not an image" in
      let outcome = Preview.generate (Backend.config backend) backend bad in
      check "corrupt image reports failure"
        (match outcome with Preview.Failed _ -> true | _ -> false)
        "expected failure";
      check "corrupt image no preview set"
        (preview_ref backend bad.Catalog.id = None)
        "preview set on failure";
      check_equal "corrupt image still readable"
        (Backend.get backend bad.Catalog.id)
        "not an image";
      let text = Backend.put backend ~name:"note.txt" "hello" in
      let outcome = Preview.generate (Backend.config backend) backend text in
      check "text skipped"
        (match outcome with Preview.Skipped _ -> true | _ -> false)
        "expected skip";
      check "text no preview"
        (preview_ref backend text.Catalog.id = None)
        "preview set for text")

let test_config_limits () =
  with_backend ~thumbnails_enabled:false ~thumbnail_max_source_bytes:16 "limits"
    (fun _dir _config backend ->
      let png = Backend.put backend ~name:"tiny.png" png_fixture in
      let report = Preview.run (Backend.config backend) backend in
      check "disabled generates nothing"
        (report.generated = 0 && report.entries = [])
        "disabled run generated entries";
      check "disabled no preview"
        (preview_ref backend png.Catalog.id = None)
        "preview set while disabled");
  with_backend ~thumbnail_max_source_bytes:16 "max-source"
    (fun _dir _config backend ->
      let png = Backend.put backend ~name:"tiny.png" png_fixture in
      let report = Preview.run (Backend.config backend) backend in
      check "large source skipped"
        (report.generated = 0 && report.skipped = 1)
        "large source was not skipped";
      check "large source no preview"
        (preview_ref backend png.Catalog.id = None)
        "preview set for oversized source")

let test_run_limit () =
  with_backend "limit" (fun _dir _config backend ->
      let a = Backend.put backend ~name:"a.png" png_fixture in
      let b = Backend.put backend ~name:"b.png" jpeg_fixture in
      let catalog = Backend.catalog backend in
      Catalog.set_preview_ref catalog ~object_id:a.Catalog.id ~preview_ref:None;
      Catalog.set_preview_ref catalog ~object_id:b.Catalog.id ~preview_ref:None;
      let report = Preview.run ~limit:1 (Backend.config backend) backend in
      check "limit processes one"
        (List.length report.entries = 1)
        "limit ignored";
      let previews =
        [ a.Catalog.id; b.Catalog.id ]
        |> List.filter_map (fun id ->
            match Catalog.get_object catalog id with
            | Some obj -> obj.Catalog.preview_ref
            | None -> None)
      in
      check "limit leaves one without preview"
        (List.length previews = 1)
        "unexpected preview count";
      let report = Preview.run (Backend.config backend) backend in
      check "second run fills remaining" (report.generated = 1)
        "remaining object not generated")

let test_video () =
  match (Thumbnail.find_in_path "ffmpeg", Thumbnail.image_tool ()) with
  | None, _ | _, None ->
      incr skipped;
      Printf.printf
        "skipping video preview test: ffmpeg or ImageMagick missing\n"
  | Some ffmpeg, Some _ ->
      with_backend "video" (fun dir _config backend ->
          let fixture = Filename.concat dir "fixture.mp4" in
          let cmd =
            Printf.sprintf
              "%s -y -v error -f lavfi -i \
               testsrc=size=64x48:rate=10:duration=2 -pix_fmt yuv420p -c:v \
               mpeg4 -q:v 5 %s"
              (Filename.quote ffmpeg) (Filename.quote fixture)
          in
          let code = Sys.command cmd in
          if code <> 0 then incr skipped
          else begin
            let ic = open_in_bin fixture in
            let data = really_input_string ic (in_channel_length ic) in
            close_in ic;
            let video = Backend.put backend ~name:"clip.mp4" data in
            check_generated "video preview" backend video data
          end)

let test_cli cli =
  let dir = make_temp_dir "cli" in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let config_path = Filename.concat dir "config.json" in
      let oc = open_out config_path in
      output_string oc
        (Yojson.Basic.to_string
           (`Assoc [ ("data_dir", `String (Filename.concat dir "data")) ]));
      close_out oc;
      let run args =
        let out = Filename.temp_file "discstore-thumb-cli-out" ".txt" in
        let err = Filename.temp_file "discstore-thumb-cli-err" ".txt" in
        let cmd =
          Printf.sprintf "DISCSTORE_MASTER_KEY=%s %s --config %s %s > %s 2> %s"
            (Filename.quote (master_key ()))
            (Filename.quote cli)
            (Filename.quote config_path)
            (String.concat " " (List.map Filename.quote args))
            (Filename.quote out) (Filename.quote err)
        in
        let code = Sys.command cmd in
        let read path =
          let ic = open_in_bin path in
          Fun.protect
            ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic))
        in
        let stdout = read out and stderr = read err in
        Sys.remove out;
        Sys.remove err;
        (code, stdout, stderr)
      in
      let code, out, err = run [ "volume"; "add"; "vol-cli" ] in
      if code <> 0 then
        fail "cli setup"
          (Printf.sprintf "exit=%d stdout=%s stderr=%s" code out err);
      let source = Filename.concat dir "broken.png" in
      let oc = open_out_bin source in
      output_string oc "not an image";
      close_out oc;
      let code, out, err = run [ "put"; source ] in
      if code <> 0 then
        fail "cli put"
          (Printf.sprintf "exit=%d stdout=%s stderr=%s" code out err);
      let id = String.trim out in
      let code, out, err = run [ "thumbs" ] in
      check "cli corrupt exit nonzero" (code <> 0)
        (Printf.sprintf "exit=%d stdout=%s stderr=%s" code out err);
      check "cli reports failed" (String.contains out 'f') out;
      let code, out, err = run [ "stat"; id ] in
      check "cli stat ok after failure" (code = 0)
        (Printf.sprintf "exit=%d stdout=%s stderr=%s" code out err);
      check "cli stat preview null"
        (find_substring out "\"preview_ref\": null" 0 <> None)
        out)

let () =
  let cli =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "../bin/discstore.exe"
  in
  run "image fixtures" test_image_fixtures;
  run "corrupt and non-image" test_corrupt_and_non_image;
  run "config limits" test_config_limits;
  run "run limit" test_run_limit;
  run "video" test_video;
  run "cli" (fun () -> test_cli cli);
  if !failures = [] then
    Printf.printf "all %d preview tests passed (%d skipped)\n" !tests_run
      !skipped
  else begin
    List.rev !failures |> List.iter (fun f -> Printf.eprintf "FAIL: %s\n" f);
    Printf.eprintf "%d/%d preview tests failed\n" (List.length !failures)
      !tests_run;
    exit 1
  end
