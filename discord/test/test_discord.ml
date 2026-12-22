open Discstore
open Discstore_discord
open Discord_backend

module _ : Discstore.Blob_store.S with type t = Discord_backend.t =
  Discord_backend.Blob_store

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
      ("discstore-discord-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let with_temp_catalog label f =
  let dir = make_temp_dir label in
  Fun.protect
    ~finally:(fun () -> remove_tree dir)
    (fun () ->
      let catalog = Catalog.open_ (Filename.concat dir "catalog.sqlite") in
      Fun.protect
        ~finally:(fun () -> Catalog.close catalog)
        (fun () -> f catalog))

let name_of index =
  Naming.encode
    {
      Naming.kind = Naming.Chunk;
      hash = Crypto.blake2b_256 (Printf.sprintf "chunk-%d" index);
      sequence = index;
      codec = "z";
      flags = 0;
    }

let with_fake f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let fake = Fake_discord.start ~sw ~net ~clock in
  f ~sw ~net ~clock fake

let create_backend ?(channel_id = "chan1") ?channels ?batch_size ?timeout
    ?max_attempts ?max_rate_attempts ?(backoff_base = 0.001)
    ?(backoff_max = 0.005) ?(jitter = 0.0) ?global_rps ?url_refresh_margin
    ?max_file_bytes ?catalog ?volume_id ~sw ~net ~clock fake () =
  let global_rps = Option.value global_rps ~default:1000 in
  Discord_backend.create
    ~endpoint:(Fake_discord.endpoint fake)
    ~token:"test-token" ~channel_id ?channels ?batch_size ?timeout ?max_attempts
    ?max_rate_attempts ~backoff_base ~backoff_max ~jitter ~global_rps
    ?url_refresh_margin ?max_file_bytes ?catalog ?volume_id ~pooling:false ~sw
    ~net ~clock ()

let json_error_response status body =
  {
    Fake_discord.status;
    body;
    headers = [ ("content-type", "application/json") ];
  }

let rate_limit_forced ?(global = false) ?(retry_after = 0.02) () =
  let scope = if global then "global" else "user" in
  {
    Fake_discord.status = 429;
    body =
      Yojson.Safe.to_string
        (`Assoc
           [
             ("message", `String "You are being rate limited.");
             ("retry_after", `Float retry_after);
             ("global", `Bool global);
           ]);
    headers =
      [
        ("content-type", "application/json");
        ("retry-after", Printf.sprintf "%.3f" retry_after);
        ("x-ratelimit-scope", scope);
      ];
  }

let ok_result name = function
  | Ok value -> value
  | Error error ->
      fail name (error_to_string error);
      failwith (name ^ " failed")

let error_result name = function
  | Ok _ ->
      fail name "expected an error";
      None
  | Error error -> Some error

let check_nonce_lengths name fake =
  Fake_discord.requests fake
  |> List.iter (fun (info : Fake_discord.request_info) ->
      if info.method_ = "POST" && info.path = "/channels/chan1/messages" then
        match info.nonce with
        | Some nonce ->
            check (name ^ " nonce length")
              (String.length nonce <= 25)
              (Printf.sprintf "nonce length %d exceeds 25" (String.length nonce))
        | None -> fail (name ^ " nonce present") "upload request missing nonce")

let test_upload_single_and_ten () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let backend = create_backend ~sw ~net ~clock fake () in
  let data1 = "single attachment payload" in
  let name1 = name_of 1 in
  let location1 =
    put_result backend ~name:name1 ~data:data1 |> ok_result "single put"
  in
  check "single location parses"
    (Location.parse location1 <> None)
    "location should parse";
  let parsed = Option.get (Location.parse location1) in
  check_equal "single location channel" parsed.Location.channel_id "chan1";
  check_equal "single location filename" parsed.filename name1;
  check_equal "single roundtrip"
    (get_result backend ~location:location1 |> ok_result "single get")
    data1;
  let messages = Fake_discord.messages fake in
  check "single upload message count" (List.length messages = 1) "one message";
  let single_message = List.hd messages in
  check "single upload location message id"
    (parsed.message_id = single_message.Fake_discord.id)
    "location should carry message id";
  let attachments = single_message.Fake_discord.attachments in
  check "single upload attachment count"
    (List.length attachments = 1)
    "one file";
  check_equal "single location attachment id" parsed.attachment_id
    (List.hd attachments).id;
  let requests = Fake_discord.requests fake in
  check "single request count" (List.length requests = 1) "one POST";
  let request = List.hd requests in
  check_equal "single method" request.Fake_discord.method_ "POST";
  check_equal "single path" request.path "/channels/chan1/messages";
  check "single multipart one file" (List.length request.files = 1) "one file";
  check "single multipart payload has one attachment"
    (match request.json with
    | Some json -> (
        match Yojson.Safe.Util.member "attachments" json with
        | `List items -> List.length items = 1
        | _ -> false)
    | None -> false)
    "payload attachments";
  check "single auth header present"
    (match Fake_discord.header_value request.headers "authorization" with
    | Some "Bot test-token" -> true
    | _ -> false)
    "missing bot auth";
  let items =
    List.init 10 (fun i -> (name_of (100 + i), Printf.sprintf "ten-%d" i))
  in
  let locations = put_batch_result backend items |> ok_result "ten put_batch" in
  check "ten batch locations"
    (List.length locations = 10)
    "expected 10 locations";
  let messages = Fake_discord.messages fake in
  check "ten batch message count" (List.length messages = 2) "two messages";
  let ten_message =
    List.find (fun m -> List.length m.Fake_discord.attachments = 10) messages
  in
  check "ten batch one message has 10"
    (List.length ten_message.Fake_discord.attachments = 10)
    "10 in one message";
  List.iteri
    (fun i (name, data) ->
      let location = List.nth locations i in
      let parsed = Option.get (Location.parse location) in
      check_equal
        ("ten location filename " ^ string_of_int i)
        parsed.filename name;
      check_equal
        ("ten location message id " ^ string_of_int i)
        parsed.message_id ten_message.id;
      let got =
        get_result backend ~location |> ok_result ("ten get " ^ string_of_int i)
      in
      check_equal ("ten data " ^ string_of_int i) got data)
    items;
  let requests = Fake_discord.requests fake in
  check "ten request count" (List.length requests = 2) "one batch request";
  let second = List.nth requests 1 in
  check "ten multipart file count" (List.length second.files = 10) "ten files";
  check "ten multipart payload list"
    (match second.json with
    | Some json -> (
        match Yojson.Safe.Util.member "attachments" json with
        | `List items -> List.length items = 10
        | _ -> false)
    | None -> false)
    "ten attachments payload";
  check_nonce_lengths "upload_single_and_ten" fake

let test_batch_queue_partial_flush () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let backend = create_backend ~sw ~net ~clock fake () in
  let batch = create_batch backend in
  for i = 0 to 6 do
    let name = name_of (200 + i) in
    let data = Printf.sprintf "queued-%d" i in
    add_to_batch backend batch ~name ~data |> ok_result "queue add"
  done;
  check "partial batch not sent yet"
    (Fake_discord.message_count fake = 0)
    "should wait for flush";
  let queued_locations = flush_batch backend batch |> ok_result "queue flush" in
  check "queued flush locations"
    (List.length queued_locations = 7)
    "7 locations";
  check "queued flush one message"
    (Fake_discord.message_count fake = 1)
    "one message";
  check "queued flush partial count"
    (List.length (List.hd (Fake_discord.messages fake)).attachments = 7)
    "7 attachments";
  let items =
    List.init 13 (fun i -> (name_of (300 + i), Printf.sprintf "batched-%d" i))
  in
  let locations = put_batch_result backend items |> ok_result "put_batch 13" in
  check "put_batch 13 locations" (List.length locations = 13) "13 locations";
  let messages = Fake_discord.messages fake in
  check "put_batch 13 two new messages"
    (List.length messages = 3)
    "expected 3 total messages";
  let counts =
    List.map (fun m -> List.length m.Fake_discord.attachments) messages
    |> List.sort compare
  in
  check "put_batch 13 split 10 and 3"
    (counts = [ 3; 7; 10 ])
    "expected attachment counts 3,7,10";
  List.iteri
    (fun i (name, data) ->
      let location = List.nth locations i in
      check_equal
        ("batch location name " ^ string_of_int i)
        name (Option.get (Location.parse location)).filename;
      check_equal
        ("batch data " ^ string_of_int i)
        (get_result backend ~location |> ok_result "batch get")
        data)
    items;
  check_nonce_lengths "batch_queue_partial_flush" fake

let test_split_on_failure () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let attempts = ref 0 in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
        then begin
          incr attempts;
          if List.length info.files > 1 then
            Respond
              (json_error_response 500 {|{"message":"internal error","code":0}|})
          else Continue
        end
        else Continue);
  let backend =
    create_backend ~sw ~net ~clock ~max_attempts:2 ~batch_size:10 fake ()
  in
  let items =
    List.init 10 (fun i -> (name_of (400 + i), Printf.sprintf "split-%d" i))
  in
  let locations =
    put_batch_result backend items |> ok_result "split put_batch"
  in
  check "split locations" (List.length locations = 10) "10 locations";
  let counts =
    Fake_discord.requests fake
    |> List.filter_map (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
        then Some (List.length info.files)
        else None)
  in
  let first_index value =
    let rec loop index = function
      | [] -> None
      | value' :: _ when value' = value -> Some index
      | _ :: rest -> loop (index + 1) rest
    in
    loop 0 counts
  in
  let i10 = Option.get (first_index 10) in
  let i5 = Option.get (first_index 5) in
  let i2 = Option.get (first_index 2) in
  let i1 = Option.get (first_index 1) in
  check "split order 10 before 5" (i10 < i5) "split order";
  check "split order 5 before 2" (i5 < i2) "split order";
  check "split order 2 before 1" (i2 < i1) "split order";
  check "split messages all single attachment"
    (List.for_all
       (fun m -> List.length m.Fake_discord.attachments = 1)
       (Fake_discord.messages fake))
    "each split message should have 1 attachment";
  List.iteri
    (fun i (_, data) ->
      check_equal
        ("split data " ^ string_of_int i)
        (get_result backend ~location:(List.nth locations i)
        |> ok_result "split get")
        data)
    items;
  check_nonce_lengths "split_on_failure" fake;
  ignore !attempts

let test_timeout_nonce_dedup () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let delayed = ref false in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
          && not !delayed
        then begin
          delayed := true;
          Create_then_delay 0.15
        end
        else Continue);
  let backend =
    create_backend ~sw ~net ~clock ~timeout:0.05 ~max_attempts:3 fake ()
  in
  let name = name_of 650 in
  let data = "timeout-nonce-retry" in
  let location = put_result backend ~name ~data |> ok_result "timeout put" in
  check_equal "timeout roundtrip"
    (get_result backend ~location |> ok_result "timeout get")
    data;
  check "timeout dedup message count"
    (Fake_discord.message_count fake = 1)
    "same nonce should return one message";
  check "timeout dedup saw duplicate"
    (fake.Fake_discord.duplicates = 1)
    "fake should observe nonce dedup";
  let posts =
    Fake_discord.requests fake
    |> List.filter (fun info ->
        info.Fake_discord.method_ = "POST"
        && info.path = "/channels/chan1/messages")
  in
  check "timeout retried once" (List.length posts = 2) "two attempts";
  let nonces =
    List.filter_map (fun (info : Fake_discord.request_info) -> info.nonce) posts
  in
  check "timeout retry reused nonce"
    (List.length nonces = 2 && List.hd nonces = List.nth nonces 1)
    "retry must reuse the same nonce";
  check "timeout nonce length limited"
    (List.for_all (fun nonce -> String.length nonce <= 25) nonces)
    "timeout retry nonce must be at most 25 characters";
  check_nonce_lengths "timeout_nonce_dedup" fake

let test_fake_nonce_contract () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let rest =
    Discord.Rest.create
      ~endpoint:(Fake_discord.endpoint fake)
      ~sw ~net ~clock ~token:"test-token" ~pooling:false ()
  in
  let channel = Discord.Channel.create "chan1" in
  let upload = Discord.Attachment.Upload.create ~name:"nonce.txt" "data" in
  let result =
    Discord.Rest.catch (fun () ->
        Discord.Message.send_files rest channel ~nonce:(String.make 26 'a')
          [ upload ])
  in
  (match result with
  | Error (Discord.Rest.Http { status; body; _ }) ->
      check "fake nonce contract status" (status = 400) "status 400";
      let json = Yojson.Safe.from_string body in
      let open Yojson.Safe.Util in
      check "fake nonce contract code"
        (member "code" json = `Int 50035)
        "code 50035";
      let error_entry =
        json |> member "errors" |> member "nonce" |> member "_errors" |> index 0
      in
      check_equal "fake nonce contract error code"
        (member "code" error_entry |> to_string)
        "NONCE_TYPE_TOO_LONG";
      check_equal "fake nonce contract message"
        (member "message" error_entry |> to_string)
        "Must be 25 or fewer in length.";
      check "fake nonce rejection no message"
        (Fake_discord.message_count fake = 0)
        "rejected nonce should not create a message"
  | Error _ -> fail "fake nonce contract" "expected an HTTP error"
  | Ok _ -> fail "fake nonce contract" "expected rejection");
  let upload_ok =
    Discord.Attachment.Upload.create ~name:"nonce-ok.txt" "data"
  in
  (match
     Discord.Rest.catch (fun () ->
         Discord.Message.send_files rest channel ~nonce:(String.make 25 'b')
           [ upload_ok ])
   with
  | Ok _ -> ()
  | Error _ -> fail "fake nonce contract boundary" "25-char nonce rejected");
  check "fake nonce boundary message count"
    (Fake_discord.message_count fake = 1)
    "accepted nonce should create one message"

let test_rate_limit_headers_and_429 () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  fake.Fake_discord.rate_limit <- Some { Fake_discord.limit = 5; window = 0.35 };
  let backend = create_backend ~sw ~net ~clock fake () in
  let start = Eio.Time.now clock in
  for i = 0 to 5 do
    let name = name_of (500 + i) in
    let location =
      put_result backend ~name ~data:(Printf.sprintf "rate-%d" i)
      |> ok_result "rate header put"
    in
    check "rate header get"
      (get_result backend ~location
      |> ok_result "rate header get"
      = Printf.sprintf "rate-%d" i)
      "roundtrip"
  done;
  let elapsed = Eio.Time.now clock -. start in
  let requests = Fake_discord.requests fake in
  check "rate header requests" (List.length requests = 6) "6 requests";
  check "sixth request waits for reset" (elapsed >= 0.25)
    (Printf.sprintf "elapsed %.3f too short" elapsed);
  fake.Fake_discord.rate_limit <- None;
  let limited = ref 0 in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
          && !limited < 4
        then begin
          incr limited;
          Respond (rate_limit_forced ~global:false ~retry_after:0.02 ())
        end
        else Continue);
  let before = List.length (Fake_discord.requests fake) in
  let location =
    put_result backend ~name:(name_of 600) ~data:"after-429"
    |> ok_result "429 put"
  in
  check_equal "429 data"
    (get_result backend ~location |> ok_result "429 get")
    "after-429";
  let after = List.length (Fake_discord.requests fake) in
  check "429 requeued after retries"
    (after - before = 5)
    (Printf.sprintf "expected 5 attempts, saw %d" (after - before));
  limited := 0;
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
          && !limited < 4
        then begin
          incr limited;
          Respond (rate_limit_forced ~global:true ~retry_after:0.02 ())
        end
        else Continue);
  let before = List.length (Fake_discord.requests fake) in
  let location =
    put_result backend ~name:(name_of 601) ~data:"after-global-429"
    |> ok_result "global 429 put"
  in
  check_equal "global 429 data"
    (get_result backend ~location |> ok_result "global 429 get")
    "after-global-429";
  check "global 429 requeued after retries"
    (List.length (Fake_discord.requests fake) - before = 5)
    "global 429 attempts"

let test_413_shrink () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  with_temp_catalog "shrink" @@ fun catalog ->
  let volume =
    Catalog.add_volume catalog ~id:"vol1" ~guild_id:"g1" ~channel_id:"chan1"
      ~max_file_bytes:1000
  in
  fake.Fake_discord.attachment_cap <- Some 100;
  let backend =
    create_backend ~sw ~net ~clock ~catalog ~volume_id:volume.id fake ()
  in
  check "initial max_file_bytes" (max_file_bytes backend = 1000) "initial max";
  let error =
    match
      error_result "413 put"
        (put_result backend ~name:(name_of 700) ~data:(String.make 200 'x'))
    with
    | Some error -> error
    | None -> Protocol "missing error"
  in
  (match error with
  | Too_large { status; code; max_file_bytes = shrunk } ->
      check "413 status" (status = 413) "status";
      check "413 code" (code = Some 40005) "code 40005";
      check "413 shrunk value" (shrunk = 100) "shrunk to fake cap";
      check "413 backend max" (max_file_bytes backend = 100) "backend max";
      let volume = Option.get (Catalog.get_volume catalog "vol1") in
      check "413 catalog volume max"
        (volume.Catalog.max_file_bytes = 100)
        "catalog max"
  | other -> fail "413 shrink" ("wrong error: " ^ error_to_string other));
  check "413 stopped without reupload"
    (List.length (Fake_discord.requests fake) = 2)
    "expected initial and one resize retry";
  fake.Fake_discord.attachment_cap <- None;
  let retried = ref false in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
          && not !retried
        then begin
          retried := true;
          Respond
            (json_error_response 413
               {|{"message":"Request entity too large","code":40005}|})
        end
        else Continue);
  let fresh_backend =
    create_backend ~sw ~net ~clock ~max_file_bytes:1000 fake ()
  in
  let data = String.make 20 'y' in
  let location =
    put_result fresh_backend ~name:(name_of 701) ~data
    |> ok_result "413 retry put"
  in
  check_equal "413 retry data"
    (get_result fresh_backend ~location |> ok_result "413 retry get")
    data;
  check "413 retry shrunk"
    (max_file_bytes fresh_backend < 1000)
    "max_file_bytes should shrink"

let test_unauthorized () =
  List.iter
    (fun status ->
      with_fake @@ fun ~sw ~net ~clock fake ->
      with_temp_catalog ("unauth-" ^ string_of_int status) @@ fun catalog ->
      let volume =
        Catalog.add_volume catalog ~id:"vol1" ~guild_id:"g1" ~channel_id:"chan1"
          ~max_file_bytes:1000
      in
      let called = ref false in
      fake.Fake_discord.intercept <-
        Some
          (fun info ->
            if
              info.Fake_discord.method_ = "POST"
              && info.path = "/channels/chan1/messages"
              && not !called
            then begin
              called := true;
              Respond
                (json_error_response status
                   (Printf.sprintf {|{"message":"denied","code":%d}|} status))
            end
            else Continue);
      let backend =
        create_backend ~sw ~net ~clock ~catalog ~volume_id:volume.id fake ()
      in
      let error =
        match
          error_result "unauthorized put"
            (put_result backend ~name:(name_of 800) ~data:"x")
        with
        | Some error -> error
        | None -> Protocol "missing error"
      in
      (match error with
      | Unauthorized { status = actual } when actual = status -> ()
      | _ -> fail "unauthorized" (error_to_string error));
      check "unauthorized single request"
        (List.length (Fake_discord.requests fake) = 1)
        "should not retry 401/403";
      check "unauthorized unhealthy" (not (healthy backend)) "backend unhealthy";
      let stored = Option.get (Catalog.get_volume catalog "vol1") in
      check "unauthorized catalog health"
        (stored.Catalog.health = "unhealthy")
        "catalog volume unhealthy";
      let error =
        match
          error_result "unauthorized again"
            (put_result backend ~name:(name_of 801) ~data:"x")
        with
        | Some error -> error
        | None -> Protocol "missing error"
      in
      (match error with
      | Unhealthy _ -> ()
      | _ -> fail "unauthorized again" (error_to_string error));
      check "unhealthy fails fast"
        (List.length (Fake_discord.requests fake) = 1)
        "should not call API again")
    [ 401; 403 ]

let test_5xx_retry_and_poison () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let failed = ref false in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
          && not !failed
        then begin
          failed := true;
          Respond (json_error_response 500 {|{"message":"oops","code":0}|})
        end
        else Continue);
  let backend = create_backend ~sw ~net ~clock ~max_attempts:2 fake () in
  let data = "retry after 5xx" in
  let location =
    put_result backend ~name:(name_of 900) ~data |> ok_result "5xx put"
  in
  check "5xx retried"
    (List.length (Fake_discord.requests fake) = 2)
    "2 requests";
  check_equal "5xx data"
    (get_result backend ~location |> ok_result "5xx get")
    data;
  let poisoned_name = name_of 901 in
  let poisoned = ref false in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
          && not !poisoned
        then begin
          poisoned := true;
          Respond
            (json_error_response 400
               {|{"message":"Invalid file uploaded","code":50046}|})
        end
        else Continue);
  let before = List.length (Fake_discord.requests fake) in
  let error =
    match
      error_result "poison put"
        (put_result backend ~name:poisoned_name ~data:"bad")
    with
    | Some error -> error
    | None -> Protocol "missing error"
  in
  (match error with
  | Poisoned { names; reason } ->
      check "poison names" (names = [ poisoned_name ]) "names";
      check "poison reason nonempty" (reason <> "") "reason"
  | other -> fail "poison" (error_to_string other));
  check "poison no retry"
    (List.length (Fake_discord.requests fake) - before = 1)
    "should not retry 4xx";
  let error =
    match
      error_result "poison second put"
        (put_result backend ~name:poisoned_name ~data:"bad")
    with
    | Some error -> error
    | None -> Protocol "missing error"
  in
  (match error with
  | Quarantined { name; _ } when name = poisoned_name -> ()
  | other -> fail "quarantine second put" (error_to_string other));
  check "quarantine no request"
    (List.length (Fake_discord.requests fake) - before = 1)
    "quarantined should not hit network"

let test_request_4xx_not_quarantined () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  with_temp_catalog "request-4xx" @@ fun catalog ->
  let volume =
    Catalog.add_volume catalog ~id:"vol1" ~guild_id:"g1" ~channel_id:"chan1"
      ~max_file_bytes:1000
  in
  let rejected = ref false in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages"
          && not !rejected
        then begin
          rejected := true;
          Respond
            (json_error_response 400
               {|{"message":"Invalid Form Body","code":50035,"errors":{"nonce":{"_errors":[{"code":"NONCE_TYPE_TOO_LONG","message":"Must be 25 or fewer in length."}]}}}|})
        end
        else Continue);
  let backend =
    create_backend ~sw ~net ~clock ~catalog ~volume_id:volume.id fake ()
  in
  let name = name_of 1800 in
  let data = "not-poisoned" in
  (match put_result backend ~name ~data with
  | Error (Http_4xx { status = 400; code = Some 50035; _ }) -> ()
  | Error error ->
      fail "request 4xx not quarantined"
        ("expected Http_4xx, got " ^ error_to_string error)
  | Ok _ -> fail "request 4xx not quarantined" "expected rejection");
  check "request 4xx leaves no quarantine"
    (Url_cache.quarantined backend.cache ~name = None)
    "request-level 400 must not quarantine";
  let location =
    put_result backend ~name ~data |> ok_result "request 4xx retry"
  in
  check_equal "request 4xx retry roundtrip"
    (get_result backend ~location |> ok_result "request 4xx retry get")
    data;
  check "request 4xx retry message count"
    (Fake_discord.message_count fake = 1)
    "retry should upload one message"

let test_clear_quarantine () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  with_temp_catalog "clear-quarantine" @@ fun catalog ->
  let volume =
    Catalog.add_volume catalog ~id:"vol1" ~guild_id:"g1" ~channel_id:"chan1"
      ~max_file_bytes:1000
  in
  let backend =
    create_backend ~sw ~net ~clock ~catalog ~volume_id:volume.id fake ()
  in
  let name1 = name_of 1900 in
  let name2 = name_of 1901 in
  Url_cache.quarantine backend.cache ~name:name1 ~reason:"legacy";
  Url_cache.quarantine backend.cache ~name:name2 ~reason:"legacy";
  (match put_result backend ~name:name1 ~data:"one" with
  | Error (Quarantined { name; reason }) when name = name1 && reason = "legacy"
    ->
      ()
  | Error error ->
      fail "clear quarantine blocked"
        ("expected Quarantined, got " ^ error_to_string error)
  | Ok _ -> fail "clear quarantine blocked" "expected Quarantined");
  check "clear quarantine one count"
    (Discord_backend.clear_quarantine ~name:name1 backend = 1)
    "one entry cleared";
  check "clear quarantine one removed"
    (Url_cache.quarantined backend.cache ~name:name1 = None)
    "cleared name should no longer be quarantined";
  check "clear quarantine keeps other"
    (Url_cache.quarantined backend.cache ~name:name2 = Some "legacy")
    "other name should remain quarantined";
  let location1 =
    put_result backend ~name:name1 ~data:"one"
    |> ok_result "clear quarantine upload one"
  in
  check_equal "clear quarantine one roundtrip"
    (get_result backend ~location:location1
    |> ok_result "clear quarantine get one")
    "one";
  check "clear quarantine all count"
    (Discord_backend.clear_quarantine backend = 1)
    "remaining entry cleared";
  check "clear quarantine all removed"
    (Url_cache.quarantined backend.cache ~name:name2 = None)
    "all names should be clear";
  let location2 =
    put_result backend ~name:name2 ~data:"two"
    |> ok_result "clear quarantine upload two"
  in
  check_equal "clear quarantine two roundtrip"
    (get_result backend ~location:location2
    |> ok_result "clear quarantine get two")
    "two"

let test_url_cache_refresh_and_deleted_message () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let backend = create_backend ~sw ~net ~clock ~batch_size:10 fake () in
  let items =
    List.init 12 (fun i -> (name_of (1000 + i), Printf.sprintf "refresh-%d" i))
  in
  let locations =
    put_batch_result backend items |> ok_result "refresh put_batch"
  in
  let messages = Fake_discord.messages fake in
  check "refresh two messages" (List.length messages = 2) "two messages";
  let message1 =
    List.find (fun m -> List.length m.Fake_discord.attachments = 10) messages
  in
  let message2 =
    List.find (fun m -> List.length m.Fake_discord.attachments = 2) messages
  in
  let loc1 = List.nth locations 0 in
  let loc2 = List.nth locations 11 in
  check_equal "warm read loc1"
    (get_result backend ~location:loc1 |> ok_result "warm loc1")
    "refresh-0";
  check_equal "warm read loc2"
    (get_result backend ~location:loc2 |> ok_result "warm loc2")
    "refresh-11";
  check "warm reads fetch no messages"
    (Fake_discord.get_message_calls fake = [])
    "warm reads should use cached URLs";
  Fake_discord.expire_message fake message1.id;
  check_equal "refresh read after cdn expiry"
    (get_result backend ~location:loc1 |> ok_result "refresh loc1")
    "refresh-0";
  let calls = Fake_discord.get_message_calls fake in
  check "only expired message refreshed"
    (calls = [ ("chan1", message1.id) ])
    "only message1 should be fetched";
  check_equal "other message still warm"
    (get_result backend ~location:loc2 |> ok_result "other loc2")
    "refresh-11";
  check "other message still no fetch"
    (Fake_discord.get_message_calls fake = [ ("chan1", message1.id) ])
    "message2 should not be fetched";
  Fake_discord.expire_message fake message2.id;
  Fake_discord.delete_message fake message2.id;
  let error =
    match
      error_result "deleted message get" (get_result backend ~location:loc2)
    with
    | Some error -> error
    | None -> Protocol "missing error"
  in
  (match error with
  | Message_deleted { channel_id; message_id } ->
      check_equal "deleted channel" channel_id "chan1";
      check_equal "deleted message" message_id message2.id
  | other -> fail "deleted message" (error_to_string other));
  let calls = Fake_discord.get_message_calls fake in
  check "deleted message fetched once" (List.length calls = 2) "one more fetch";
  check "deleted message fetch was message2"
    (List.nth calls 1 = ("chan1", message2.id))
    "wrong fetched message"

let test_url_cache_persistence_and_margin () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  with_temp_catalog "cache" @@ fun catalog ->
  let volume =
    Catalog.add_volume catalog ~id:"vol1" ~guild_id:"g1" ~channel_id:"chan1"
      ~max_file_bytes:1000
  in
  let backend =
    create_backend ~sw ~net ~clock ~catalog ~volume_id:volume.id fake ()
  in
  let data = "persistent-cache" in
  let location =
    put_result backend ~name:(name_of 1100) ~data |> ok_result "cache put"
  in
  check "cache initial no fetch"
    (Fake_discord.get_message_calls fake = [])
    "upload should populate cache";
  let backend2 =
    create_backend ~sw ~net ~clock ~catalog ~volume_id:volume.id fake ()
  in
  check_equal "warm read after reopen"
    (get_result backend2 ~location |> ok_result "reopen get")
    data;
  check "reopened cache no fetch"
    (Fake_discord.get_message_calls fake = [])
    "persisted cache should be warm";
  let backend3 =
    create_backend ~sw ~net ~clock ~catalog ~volume_id:volume.id
      ~url_refresh_margin:100000.0 fake ()
  in
  check_equal "preemptive refresh read"
    (get_result backend3 ~location |> ok_result "margin get")
    data;
  check "preemptive refresh fetched message"
    (List.length (Fake_discord.get_message_calls fake) = 1)
    "near-expiry URL should refresh"

let test_duplicate_batch_filenames () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let backend = create_backend ~sw ~net ~clock ~batch_size:10 fake () in
  let name = name_of 1500 in
  let locations =
    put_batch_result backend [ (name, "first"); (name, "second") ]
    |> ok_result "duplicate filename batch"
  in
  check "duplicate batch locations" (List.length locations = 2) "two locations";
  check "duplicate batch locations differ"
    (List.nth locations 0 <> List.nth locations 1)
    "locations should differ by attachment id";
  check "duplicate batch one message"
    (Fake_discord.message_count fake = 1)
    "both attachments should be in one message";
  check_equal "duplicate batch first data"
    (get_result backend ~location:(List.nth locations 0)
    |> ok_result "duplicate first get")
    "first";
  check_equal "duplicate batch second data"
    (get_result backend ~location:(List.nth locations 1)
    |> ok_result "duplicate second get")
    "second";
  List.iter
    (fun location ->
      check "duplicate batch location exists" (exists backend ~location)
        "location should exist")
    locations

let test_exists_semantics () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let backend = create_backend ~sw ~net ~clock fake () in
  let name = name_of 1600 in
  let location =
    put_result backend ~name ~data:"exists" |> ok_result "exists upload"
  in
  check "exists uploaded location" (exists backend ~location) "should exist";
  let parsed = Option.get (Location.parse location) in
  let wrong_filename =
    Location.encode { parsed with Location.filename = name_of 1601 }
  in
  check "exists wrong filename"
    (not (exists backend ~location:wrong_filename))
    "filename mismatch should not exist";
  let never_uploaded =
    Location.encode
      {
        Location.channel_id = "chan1";
        message_id = "999999";
        attachment_id = "999999";
        filename = name;
      }
  in
  check "exists never uploaded"
    (not (exists backend ~location:never_uploaded))
    "unknown location should not exist";
  check "exists invalid location"
    (not (exists backend ~location:"not-a-location"))
    "invalid location should not exist";
  delete_result backend ~location |> ok_result "exists delete";
  check "exists after tombstone"
    (not (exists backend ~location))
    "tombstoned location should not exist";
  check "exists purge"
    (purge_deleted backend |> ok_result "exists purge" = 1)
    "message should purge";
  check "exists after purge"
    (not (exists backend ~location))
    "purged location should not exist"

let test_purge_not_found () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let backend = create_backend ~sw ~net ~clock fake () in
  let name = name_of 1700 in
  let location =
    put_result backend ~name ~data:"already gone" |> ok_result "gone upload"
  in
  delete_result backend ~location |> ok_result "gone tombstone";
  let parsed = Option.get (Location.parse location) in
  Fake_discord.delete_message fake parsed.message_id;
  check "single purge treats 404 as gone"
    (purge_deleted backend |> ok_result "single purge 404" = 1)
    "404 should be treated as success";
  check "single purge cleared list" (list backend = []) "cache should clear";
  check "single purge after 404 exists false"
    (not (exists backend ~location))
    "location should be gone";
  let names = [ (name_of 1701, "bulk-1"); (name_of 1702, "bulk-2") ] in
  let locations =
    List.map
      (fun (name, data) ->
        put_result backend ~name ~data |> ok_result "bulk upload")
      names
  in
  let message_ids =
    List.map
      (fun location ->
        (Option.get (Location.parse location)).Location.message_id)
      locations
  in
  List.iter
    (fun location ->
      delete_result backend ~location |> ok_result "bulk tombstone")
    locations;
  let bulk_called = ref false in
  fake.Fake_discord.intercept <-
    Some
      (fun info ->
        if
          info.Fake_discord.method_ = "POST"
          && info.path = "/channels/chan1/messages/bulk-delete"
          && not !bulk_called
        then begin
          bulk_called := true;
          Respond
            (json_error_response 404
               {|{"message":"Unknown Message","code":10008}|})
        end
        else Continue);
  check "bulk purge treats 404 as gone"
    (purge_deleted backend |> ok_result "bulk purge 404" = 2)
    "bulk 404 should clear local rows";
  check "bulk purge called bulk endpoint" !bulk_called "bulk endpoint used";
  check "bulk purge cleared list" (list backend = []) "cache should clear";
  List.iter
    (fun message_id ->
      check "bulk purge fallback deleted message"
        (match Hashtbl.find_opt fake.messages message_id with
        | Some message -> message.Fake_discord.deleted
        | None -> false)
        "fallback should delete each message";
      check "bulk purge fallback used single delete"
        (List.mem ("chan1", message_id) fake.Fake_discord.single_deletes)
        "fallback should call single delete")
    message_ids

let test_delete_and_purge () =
  with_fake @@ fun ~sw ~net ~clock fake ->
  let backend = create_backend ~sw ~net ~clock ~batch_size:10 fake () in
  let items =
    List.init 12 (fun i -> (name_of (1200 + i), Printf.sprintf "delete-%d" i))
  in
  let locations =
    put_batch_result backend items |> ok_result "delete put_batch"
  in
  let messages = Fake_discord.messages fake in
  let message1 =
    List.find (fun m -> List.length m.Fake_discord.attachments = 10) messages
  in
  let message2 =
    List.find (fun m -> List.length m.Fake_discord.attachments = 2) messages
  in
  let msg1_locations = List.filteri (fun i _ -> i < 10) locations in
  let msg2_locations = List.filteri (fun i _ -> i >= 10) locations in
  List.iter
    (fun location ->
      delete_result backend ~location |> ok_result "delete tombstone";
      check "deleted location not exists"
        (not (exists backend ~location))
        "exists should be false")
    (List.filteri (fun i _ -> i < 2) msg1_locations);
  check_equal "deleted location get error"
    (match
       error_result "deleted get"
         (get_result backend ~location:(List.hd msg1_locations))
     with
    | Some (Message_deleted _) -> "deleted"
    | _ -> "other")
    "deleted";
  check "purge before all deleted no message delete"
    (purge_deleted backend |> ok_result "purge early" = 0)
    "should not purge partially deleted message";
  check "no delete yet"
    (fake.Fake_discord.bulk_deletes = []
    && fake.Fake_discord.single_deletes = [])
    "no delete API yet";
  List.iter
    (fun location -> delete_result backend ~location |> ok_result "delete rest")
    msg1_locations;
  let purged = purge_deleted backend |> ok_result "purge msg1" in
  check "purged one message" (purged = 1) "one message";
  check "single message purge uses single delete"
    (fake.Fake_discord.single_deletes = [ ("chan1", message1.id) ])
    "single delete endpoint";
  check "no bulk delete for one message"
    (fake.Fake_discord.bulk_deletes = [])
    "bulk delete should wait for multiple messages";
  check "msg2 still listed"
    (List.length (list backend) = 2)
    "msg2 locations should remain";
  List.iter
    (fun location -> delete_result backend ~location |> ok_result "delete msg2")
    msg2_locations;
  let new1 = name_of 1300 in
  let new2 = name_of 1301 in
  let loc_new1 =
    put_result backend ~name:new1 ~data:"new1" |> ok_result "new1 upload"
  in
  let loc_new2 =
    put_result backend ~name:new2 ~data:"new2" |> ok_result "new2 upload"
  in
  delete_result backend ~location:loc_new1 |> ok_result "delete new1";
  delete_result backend ~location:loc_new2 |> ok_result "delete new2";
  let purged = purge_deleted backend |> ok_result "purge remaining" in
  check "purged three messages" (purged = 3) "expected 3 messages";
  check "bulk delete multiple messages"
    (List.length fake.Fake_discord.bulk_deletes = 1)
    "one bulk delete";
  let channel, message_ids = List.hd fake.Fake_discord.bulk_deletes in
  check_equal "bulk delete channel" channel "chan1";
  check "bulk delete contains all messages"
    (List.length message_ids = 3 && List.mem message2.id message_ids)
    "expected message ids";
  check "list empty after purge" (list backend = []) "nothing left";
  check "message2 removed"
    (Option.get (Hashtbl.find_opt fake.messages message2.id))
      .Fake_discord.deleted "message2 should be deleted"

let () =
  run "upload_single_and_ten" test_upload_single_and_ten;
  run "batch_queue_partial_flush" test_batch_queue_partial_flush;
  run "split_on_failure" test_split_on_failure;
  run "timeout_nonce_dedup" test_timeout_nonce_dedup;
  run "fake_nonce_contract" test_fake_nonce_contract;
  run "rate_limit_headers_and_429" test_rate_limit_headers_and_429;
  run "413_shrink" test_413_shrink;
  run "unauthorized" test_unauthorized;
  run "5xx_retry_and_poison" test_5xx_retry_and_poison;
  run "request_4xx_not_quarantined" test_request_4xx_not_quarantined;
  run "clear_quarantine" test_clear_quarantine;
  run "url_cache_refresh_and_deleted_message"
    test_url_cache_refresh_and_deleted_message;
  run "url_cache_persistence_and_margin" test_url_cache_persistence_and_margin;
  run "duplicate_batch_filenames" test_duplicate_batch_filenames;
  run "exists_semantics" test_exists_semantics;
  run "purge_not_found" test_purge_not_found;
  run "delete_and_purge" test_delete_and_purge;
  if !failures <> [] then begin
    List.rev !failures
    |> List.iter (fun message -> Printf.eprintf "FAIL: %s\n" message);
    Printf.eprintf "%d check(s) failed\n" (List.length !failures);
    exit 1
  end
  else Printf.printf "%d discord tests passed\n" !tests_run
