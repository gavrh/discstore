open Discstore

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
      ("discstore-integration-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key =
  "00112233445566778899aabbccddeeff00112233445566778899aabbccddeeff"

let with_temp_dir label f =
  let dir = make_temp_dir label in
  Fun.protect ~finally:(fun () -> remove_tree dir) (fun () -> f dir)

let write_file path content =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content)

let write_config dir fields =
  let path = Filename.concat dir "discstore.json" in
  write_file path (Yojson.Basic.to_string (`Assoc fields));
  path

let expect_config_error name f =
  try
    ignore (f ());
    fail name "expected Config.Error";
    None
  with
  | Config.Error message -> Some message
  | exn ->
      fail name ("unexpected exception: " ^ Printexc.to_string exn);
      None

let test_config_defaults_and_discord () =
  Unix.putenv Config.master_key_env master_key;
  with_temp_dir "config" @@ fun dir ->
  let path = write_config dir [ ("data_dir", `String dir) ] in
  let config = Config.load path in
  check_equal "config default backend" config.backend "local";
  check "config default discord batch"
    (config.discord_batch_size = 10)
    "batch size default";
  check "config default discord margin"
    (config.discord_url_refresh_margin = 300.0)
    "refresh margin default";
  check "config default discord timeout"
    (config.discord_timeout = 30.0)
    "timeout default";
  check "config default discord endpoint"
    (config.discord_endpoint = None)
    "endpoint default";
  check "config default discord channels"
    (config.discord_channels = [])
    "channels default";
  let path =
    write_config dir
      [
        ("data_dir", `String dir);
        ("backend", `String "discord");
        ("discord_batch_size", `Int 4);
        ("discord_url_refresh_margin", `Float 120.5);
        ("discord_timeout", `Int 12);
        ("discord_endpoint", `String "http://127.0.0.1:9999");
        ("discord_channels", `List [ `String "chan1"; `String "chan2" ]);
        ("discord_guild_id", `String "guild1");
      ]
  in
  let config = Config.load path in
  check_equal "config discord backend" config.backend "discord";
  check "config discord batch" (config.discord_batch_size = 4) "batch size";
  check "config discord margin"
    (config.discord_url_refresh_margin = 120.5)
    "refresh margin";
  check "config discord timeout" (config.discord_timeout = 12.0) "timeout";
  check "config discord endpoint"
    (config.discord_endpoint = Some "http://127.0.0.1:9999")
    "endpoint";
  check "config discord channels"
    (config.discord_channels = [ "chan1"; "chan2" ])
    "channels";
  check_equal "config discord guild" config.discord_guild_id "guild1";
  let invalid_path =
    write_config dir [ ("data_dir", `String dir); ("backend", `String "other") ]
  in
  ignore
    (expect_config_error "config invalid backend" (fun () ->
         Config.load invalid_path));
  let invalid_batch =
    write_config dir
      [
        ("data_dir", `String dir);
        ("backend", `String "discord");
        ("discord_batch_size", `Int 11);
      ]
  in
  ignore
    (expect_config_error "config invalid batch" (fun () ->
         Config.load invalid_batch));
  let invalid_timeout =
    write_config dir
      [
        ("data_dir", `String dir);
        ("backend", `String "discord");
        ("discord_timeout", `Int 0);
      ]
  in
  ignore
    (expect_config_error "config invalid timeout" (fun () ->
         Config.load invalid_timeout));
  let invalid_margin =
    write_config dir
      [
        ("data_dir", `String dir);
        ("backend", `String "discord");
        ("discord_url_refresh_margin", `Float (-1.0));
      ]
  in
  ignore
    (expect_config_error "config invalid margin" (fun () ->
         Config.load invalid_margin))

let test_local_selection_default () =
  Unix.putenv Config.master_key_env master_key;
  Unix.putenv "DISCORD_TOKEN" "";
  with_temp_dir "local" @@ fun dir ->
  let config = Config.default ~data_dir:dir ~master_key () in
  let store = Discstore_discord.Backend_factory.create config in
  Fun.protect
    ~finally:(fun () -> Backend.close store)
    (fun () ->
      ignore (Backend.volume_add store ~id:"vol-local" ());
      let obj = Backend.put store ~name:"local.txt" "local payload" in
      check_equal "local roundtrip" (Backend.get store obj.id) "local payload";
      check "local clear quarantine"
        (Backend.clear_quarantine store = 0)
        "local backend should report no quarantine entries";
      check "local blob dir used"
        (Sys.file_exists config.blob_dir)
        "missing local blob dir")

let test_discord_selection_with_fake () =
  Unix.putenv Config.master_key_env master_key;
  Unix.putenv "DISCORD_TOKEN" "integration-test-token";
  with_temp_dir "discord" @@ fun dir ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let fake = Fake_discord.start ~sw ~net ~clock in
  let path =
    write_config dir
      [
        ("data_dir", `String dir);
        ("backend", `String "discord");
        ("discord_endpoint", `String (Fake_discord.endpoint fake));
        ("discord_batch_size", `Int 10);
        ("discord_url_refresh_margin", `Float 300.0);
        ("discord_timeout", `Int 5);
      ]
  in
  let config = Config.load path in
  let store = Discstore_discord.Backend_factory.create ~sw ~net ~clock config in
  Fun.protect
    ~finally:(fun () -> Backend.close store)
    (fun () ->
      ignore
        (Backend.volume_add store ~id:"vol-discord" ~guild_id:"guild1"
           ~channel_id:"chan1" ());
      let obj = Backend.put store ~name:"remote.txt" "discord payload" in
      check_equal "discord roundtrip" (Backend.get store obj.id)
        "discord payload";
      let requests = Fake_discord.requests fake in
      check "discord request reached adapter"
        (List.exists
           (fun request ->
             request.Fake_discord.method_ = "POST"
             && request.path = "/channels/chan1/messages")
           requests)
        "no POST to catalog volume channel";
      check "discord auth header"
        (List.exists
           (fun request ->
             Fake_discord.header_value request.Fake_discord.headers
               "authorization"
             = Some "Bot integration-test-token")
           requests)
        "missing bot auth";
      Catalog.execute (Backend.catalog store)
        "INSERT INTO discord_quarantine (blob_name, reason, created_at) VALUES \
         (?, ?, ?)"
        [
          Catalog.d_text "blocked.txt";
          Catalog.d_text "test";
          Catalog.d_float 0.0;
        ];
      check "discord clear quarantine count"
        (Backend.clear_quarantine store ~name:"blocked.txt" = 1)
        "expected one cleared entry";
      check "discord quarantine row cleared"
        (Catalog.query (Backend.catalog store)
           "SELECT 1 FROM discord_quarantine WHERE blob_name = ?"
           [ Catalog.d_text "blocked.txt" ]
        = [])
        "quarantine row should be deleted")

let test_discord_missing_token () =
  Unix.putenv Config.master_key_env master_key;
  with_temp_dir "no-token" @@ fun dir ->
  let config =
    Config.default ~data_dir:dir ~master_key () |> fun base ->
    { base with backend = "discord" }
  in
  Unix.putenv "DISCORD_TOKEN" "";
  let error =
    expect_config_error "discord missing token" (fun () ->
        Discstore_discord.Backend_factory.create config)
  in
  let contains haystack needle =
    let n = String.length haystack and m = String.length needle in
    let rec find i =
      if i + m > n then false
      else if String.sub haystack i m = needle then true
      else find (i + 1)
    in
    find 0
  in
  (match error with
  | Some message ->
      check "missing token names env" (contains message "DISCORD_TOKEN") message
  | None -> ());
  Unix.putenv "DISCORD_TOKEN" "sensitive-token-value";
  let error =
    expect_config_error "discord token not leaked" (fun () ->
        Discstore_discord.Backend_factory.create config)
  in
  match error with
  | Some message ->
      check "runtime error hides token"
        (not (contains message "sensitive-token-value"))
        message
  | None -> ()

let () =
  run "config_defaults_and_discord" test_config_defaults_and_discord;
  run "local_selection_default" test_local_selection_default;
  run "discord_selection_with_fake" test_discord_selection_with_fake;
  run "discord_missing_token" test_discord_missing_token;
  if !failures <> [] then begin
    List.rev !failures
    |> List.iter (fun message -> Printf.eprintf "FAIL: %s\n" message);
    Printf.eprintf "%d check(s) failed\n" (List.length !failures);
    exit 1
  end
  else Printf.printf "%d integration tests passed\n" !tests_run
