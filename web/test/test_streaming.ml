open Discstore
open Discstore_web

let failures = ref []
let tests_run = ref 0
let fail name msg = failures := (name ^ ": " ^ msg) :: !failures
let check name condition msg = if not condition then fail name msg

let check_equal name a b =
  if a <> b then
    fail name
      (Printf.sprintf "expected %S, got %S"
         (String.sub b 0 (min 120 (String.length b)))
         (String.sub a 0 (min 120 (String.length a))))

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
      ("discstore-streaming-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key () =
  match Sys.getenv_opt "DISCSTORE_MASTER_KEY" with
  | Some key -> key
  | None -> failwith "DISCSTORE_MASTER_KEY must be set for tests"

let pseudo_random_state = ref 0x369dea0f31a53f85L

let pseudo_random_bytes len =
  let out = Bytes.create len in
  let x = ref !pseudo_random_state in
  for i = 0 to len - 1 do
    x := Int64.logxor !x (Int64.shift_left !x 13);
    x := Int64.logxor !x (Int64.shift_right_logical !x 7);
    x := Int64.logxor !x (Int64.shift_left !x 17);
    pseudo_random_state := !x;
    Bytes.set out i (Char.chr (Int64.to_int (Int64.logand !x 0xffL)))
  done;
  Bytes.unsafe_to_string out

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type requester =
  ?headers:(string * string) list ->
  ?body:string ->
  string ->
  string ->
  unit ->
  response

let lowercase = String.lowercase_ascii

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let find_substring s sub start =
  let n = String.length s and m = String.length sub in
  let rec at i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else at (i + 1)
  in
  at start

let trim_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let parse_response raw =
  let i =
    match find_substring raw "\r\n\r\n" 0 with
    | Some i -> i
    | None -> failwith ("malformed HTTP response: " ^ String.escaped raw)
  in
  let head = String.sub raw 0 i in
  let body = String.sub raw (i + 4) (String.length raw - i - 4) in
  let lines = String.split_on_char '\n' head |> List.map trim_cr in
  let status =
    match lines with
    | status_line :: _ -> (
        match String.split_on_char ' ' status_line with
        | _ :: code :: _ -> int_of_string code
        | _ -> failwith ("bad status line: " ^ status_line))
    | [] -> failwith "empty response"
  in
  let headers =
    match lines with
    | _ :: rest ->
        List.filter_map
          (fun line ->
            match String.index_opt line ':' with
            | Some j ->
                Some
                  ( lowercase (String.trim (String.sub line 0 j)),
                    String.trim
                      (String.sub line (j + 1) (String.length line - j - 1)) )
            | None -> None)
          rest
    | [] -> []
  in
  { status; headers; body }

let header resp name = List.assoc_opt (lowercase name) resp.headers

let build_request meth path headers body =
  let has name = List.exists (fun (k, _) -> lowercase k = name) headers in
  let headers =
    if has "host" then headers else ("Host", "127.0.0.1") :: headers
  in
  let headers =
    if has "connection" then headers else ("Connection", "close") :: headers
  in
  let headers =
    if has "content-length" then headers
    else ("Content-Length", string_of_int (String.length body)) :: headers
  in
  let buffer = Buffer.create (256 + String.length body) in
  Printf.bprintf buffer "%s %s HTTP/1.1\r\n" meth path;
  List.iter
    (fun (name, value) -> Printf.bprintf buffer "%s: %s\r\n" name value)
    (List.rev headers);
  Buffer.add_string buffer "\r\n";
  Buffer.add_string buffer body;
  Buffer.contents buffer

let () =
  Unix.putenv Config.admin_password_env "admin-pass";
  Eio_main.run @@ fun env ->
  let request env port ?(headers = []) ?(body = "") meth path () =
    Eio.Switch.run @@ fun sw ->
    let flow =
      Eio.Net.connect ~sw env#net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    in
    Eio.Flow.copy_string (build_request meth path headers body) flow;
    Eio.Flow.shutdown flow `Send;
    let raw = Eio.Flow.read_all flow in
    parse_response raw
  in
  let with_server label f =
    let dir = make_temp_dir label in
    Fun.protect
      ~finally:(fun () -> remove_tree dir)
      (fun () ->
        let base =
          Config.default ~data_dir:dir ~master_key:(master_key ()) ()
        in
        let config =
          {
            base with
            pack_enabled = false;
            bootstrap_admin = Some "admin";
            listen_address = "127.0.0.1";
            listen_port = 0;
            session_ttl_seconds = 3600.0;
            cookie_secure = false;
          }
        in
        let api = Api.create config in
        Fun.protect
          ~finally:(fun () -> Api.close api)
          (fun () ->
            ignore
              (Store.Local.volume_add (Api.store api) ~id:"vol-test"
                 ~max_file_bytes:200_000 ());
            Eio.Switch.run @@ fun sw ->
            let socket =
              Eio.Net.listen ~sw ~reuse_addr:true ~backlog:128 env#net
                (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
            in
            let port =
              match Eio.Net.listening_addr socket with
              | `Tcp (_, port) -> port
              | _ -> failwith "unexpected listen address"
            in
            let stop, stop_resolver = Eio.Promise.create () in
            Eio.Fiber.fork ~sw (fun () ->
                Cohttp_eio.Server.run ~stop
                  ~on_error:(fun exn ->
                    Printf.eprintf "test server error: %s\n%!"
                      (Printexc.to_string exn))
                  socket (Api.make_server api));
            let request = request env port in
            Fun.protect
              ~finally:(fun () ->
                ignore (Eio.Promise.try_resolve stop_resolver ()))
              (fun () -> f request api)))
  in
  let cookie_of response =
    match header response "set-cookie" with
    | None -> failwith "missing set-cookie"
    | Some value -> (
        match String.index_opt value ';' with
        | Some i -> String.sub value 0 i
        | None -> value)
  in
  let upload_object (request : requester) ?(headers = []) ~name body =
    let response =
      request
        ~headers:(("Content-Type", "application/octet-stream") :: headers)
        ~body "POST" ("/objects?name=" ^ name) ()
    in
    check_equal ("upload " ^ name) (string_of_int response.status) "201";
    let json = Yojson.Basic.from_string response.body in
    match Yojson.Basic.Util.member "id" json with
    | `String id -> id
    | _ -> failwith ("missing id for " ^ name)
  in
  let test_range_streaming () =
    with_server "range" (fun request api ->
        let login_response =
          request
            ~headers:[ ("Content-Type", "application/json") ]
            ~body:"{\"username\":\"admin\",\"password\":\"admin-pass\"}" "POST"
            "/login" ()
        in
        check_equal "range login" (string_of_int login_response.status) "200";
        let token =
          match
            Yojson.Basic.Util.member "token"
              (Yojson.Basic.from_string login_response.body)
          with
          | `String token -> token
          | _ -> failwith "missing token"
        in
        let auth = [ ("Authorization", "Bearer " ^ token) ] in
        let data = pseudo_random_bytes 200_000 in
        let id = upload_object request ~headers:auth ~name:"multi.bin" data in
        let total = String.length data in
        let catalog = Api.catalog api in
        let chunks = Catalog.object_chunks catalog id in
        check "range object multi chunk"
          (List.length chunks >= 2)
          (string_of_int (List.length chunks));
        let boundary = (List.hd chunks).Catalog.plaintext_size in
        let full =
          request ~headers:auth "GET" ("/objects/" ^ id ^ "/content") ()
        in
        check_equal "full content status" (string_of_int full.status) "200";
        check_equal "full content bytes" full.body data;
        check_equal "full accepts ranges"
          (Option.value ~default:"" (header full "accept-ranges"))
          "bytes";
        check_equal "full content length"
          (Option.value ~default:"" (header full "content-length"))
          (string_of_int total);
        let range_request header_value =
          request
            ~headers:(("Range", header_value) :: auth)
            "GET"
            ("/objects/" ^ id ^ "/content")
            ()
        in
        let partial = range_request "bytes=10-29" in
        check_equal "range status" (string_of_int partial.status) "206";
        check_equal "range bytes" partial.body (String.sub data 10 20);
        check_equal "range content-range"
          (Option.value ~default:"" (header partial "content-range"))
          (Printf.sprintf "bytes 10-29/%d" total);
        check_equal "range accepts ranges"
          (Option.value ~default:"" (header partial "accept-ranges"))
          "bytes";
        check_equal "range content length"
          (Option.value ~default:"" (header partial "content-length"))
          "20";
        let cross_start = boundary - 10 in
        let cross_length = 20 in
        let cross =
          range_request
            (Printf.sprintf "bytes=%d-%d" cross_start
               (cross_start + cross_length - 1))
        in
        check_equal "cross range status" (string_of_int cross.status) "206";
        check_equal "cross range bytes" cross.body
          (String.sub data cross_start cross_length);
        check_equal "cross range content-range"
          (Option.value ~default:"" (header cross "content-range"))
          (Printf.sprintf "bytes %d-%d/%d" cross_start
             (cross_start + cross_length - 1)
             total);
        let suffix = range_request "bytes=-25" in
        check_equal "suffix range status" (string_of_int suffix.status) "206";
        check_equal "suffix range bytes" suffix.body
          (String.sub data (total - 25) 25);
        check_equal "suffix range content-range"
          (Option.value ~default:"" (header suffix "content-range"))
          (Printf.sprintf "bytes %d-%d/%d" (total - 25) (total - 1) total);
        let open_ended =
          range_request (Printf.sprintf "bytes=%d-" (total - 30))
        in
        check_equal "open ended range status"
          (string_of_int open_ended.status)
          "206";
        check_equal "open ended range bytes" open_ended.body
          (String.sub data (total - 30) 30);
        let clamped =
          range_request (Printf.sprintf "bytes=%d-999999" (total - 10))
        in
        check_equal "clamped range status" (string_of_int clamped.status) "206";
        check_equal "clamped range bytes" clamped.body
          (String.sub data (total - 10) 10);
        check_equal "clamped range content-range"
          (Option.value ~default:"" (header clamped "content-range"))
          (Printf.sprintf "bytes %d-%d/%d" (total - 10) (total - 1) total);
        let unsatisfiable = range_request "bytes=999999-" in
        check_equal "unsatisfiable status"
          (string_of_int unsatisfiable.status)
          "416";
        check_equal "unsatisfiable content-range"
          (Option.value ~default:"" (header unsatisfiable "content-range"))
          (Printf.sprintf "bytes */%d" total);
        let head =
          request ~headers:auth "HEAD" ("/objects/" ^ id ^ "/content") ()
        in
        check_equal "head status" (string_of_int head.status) "200";
        check_equal "head no body" head.body "";
        check_equal "head content length"
          (Option.value ~default:"" (header head "content-length"))
          (string_of_int total);
        check_equal "head accepts ranges"
          (Option.value ~default:"" (header head "accept-ranges"))
          "bytes";
        let head_range =
          request
            ~headers:(("Range", "bytes=10-19") :: auth)
            "HEAD"
            ("/objects/" ^ id ^ "/content")
            ()
        in
        check_equal "head range status" (string_of_int head_range.status) "206";
        check_equal "head range no body" head_range.body "";
        check_equal "head range content-range"
          (Option.value ~default:"" (header head_range "content-range"))
          (Printf.sprintf "bytes 10-19/%d" total);
        let first_chunk = List.hd chunks in
        let first_loc =
          List.hd (Catalog.get_locations catalog first_chunk.Catalog.id)
        in
        let backend = Store.Local.backend (Api.store api) in
        let first_blob =
          match
            Local_blob_store.get backend
              ~location:first_loc.Catalog.attachment_id
          with
          | Result.Ok blob -> blob
          | Result.Error e -> failwith e
        in
        ignore
          (Local_blob_store.delete backend
             ~location:first_loc.Catalog.attachment_id);
        Fun.protect
          ~finally:(fun () ->
            ignore
              (Local_blob_store.put backend ~name:first_loc.Catalog.blob_name
                 ~data:first_blob))
          (fun () ->
            let second_start = boundary + 5 in
            let only_needed =
              range_request
                (Printf.sprintf "bytes=%d-%d" second_start (second_start + 19))
            in
            check_equal "range reads only needed chunk status"
              (string_of_int only_needed.status)
              "206";
            check_equal "range reads only needed chunk bytes" only_needed.body
              (String.sub data second_start 20)))
  in
  let test_ui () =
    with_server "ui" (fun request _api ->
        let root_unauth = request "GET" "/" () in
        check_equal "ui root redirects to login"
          (string_of_int root_unauth.status)
          "303";
        check_equal "ui root redirect location"
          (Option.value ~default:"" (header root_unauth "location"))
          "/login";
        let login_page = request "GET" "/login" () in
        check_equal "ui login page status"
          (string_of_int login_page.status)
          "200";
        check "ui login page form"
          (find_substring login_page.body "action=\"/login\"" 0 <> None)
          "missing login form";
        check "ui login page password field"
          (find_substring login_page.body "name=\"password\"" 0 <> None)
          "missing password input";
        let login_response =
          request
            ~headers:[ ("Content-Type", "application/x-www-form-urlencoded") ]
            ~body:"username=admin&password=admin-pass" "POST" "/login" ()
        in
        check_equal "ui login status"
          (string_of_int login_response.status)
          "303";
        check_equal "ui login location"
          (Option.value ~default:"" (header login_response "location"))
          "/";
        let cookie = cookie_of login_response in
        check "ui cookie name"
          (starts_with ~prefix:"discstore_session=" cookie)
          cookie;
        let auth = [ ("Cookie", cookie) ] in
        let text = "hello text viewer" in
        let text_id =
          upload_object request ~headers:auth ~name:"note.txt" text
        in
        let svg =
          "<svg \
           xmlns=\"http://www.w3.org/2000/svg\"><script>alert(1)</script></svg>"
        in
        let svg_id = upload_object request ~headers:auth ~name:"pic.svg" svg in
        let inline_svg =
          request ~headers:auth "GET" ("/" ^ svg_id ^ "/content?inline=1") ()
        in
        check_equal "inline svg status" (string_of_int inline_svg.status) "200";
        check_equal "inline svg content type"
          (Option.value ~default:"" (header inline_svg "content-type"))
          "image/svg+xml";
        check_equal "inline svg csp"
          (Option.value ~default:""
             (header inline_svg "content-security-policy"))
          "default-src 'none'; sandbox";
        let download_svg =
          request ~headers:auth "GET" ("/" ^ svg_id ^ "/content") ()
        in
        check_equal "download svg no csp"
          (Option.value ~default:""
             (header download_svg "content-security-policy"))
          "";
        let list_response = request ~headers:auth "GET" "/" () in
        check_equal "ui list status" (string_of_int list_response.status) "200";
        check "ui list has object name"
          (find_substring list_response.body "note.txt" 0 <> None)
          list_response.body;
        check "ui list has type label"
          (find_substring list_response.body "text (.txt)" 0 <> None)
          list_response.body;
        check "ui list has upload form"
          (find_substring list_response.body "action=\"/upload\"" 0 <> None)
          list_response.body;
        check "ui list links to root hash path"
          (find_substring list_response.body ("href=\"/" ^ text_id ^ "\"") 0
          <> None)
          list_response.body;
        let blob_dir = (Api.store _api |> Store.Local.config).blob_dir in
        let moved = blob_dir ^ ".moved" in
        Sys.rename blob_dir moved;
        Fun.protect
          ~finally:(fun () -> Sys.rename moved blob_dir)
          (fun () ->
            let list_without_blobs = request ~headers:auth "GET" "/" () in
            check_equal "ui list without blobs status"
              (string_of_int list_without_blobs.status)
              "200";
            check "ui list without blobs has name"
              (find_substring list_without_blobs.body "note.txt" 0 <> None)
              "object missing from catalog list");
        let object_page = request ~headers:auth "GET" ("/" ^ text_id) () in
        check_equal "ui object page status"
          (string_of_int object_page.status)
          "200";
        check "ui text object in pre"
          (find_substring object_page.body "<pre>hello text viewer</pre>" 0
          <> None)
          object_page.body;
        check "ui object page delete form"
          (find_substring object_page.body "/delete" 0 <> None)
          object_page.body;
        check "ui object page ui content link"
          (find_substring object_page.body ("/" ^ text_id ^ "/content") 0
          <> None)
          object_page.body;
        let ui_content =
          request ~headers:auth "GET" ("/" ^ text_id ^ "/content") ()
        in
        check_equal "ui content status" (string_of_int ui_content.status) "200";
        check_equal "ui content bytes" ui_content.body text;
        check_equal "ui content length"
          (Option.value ~default:"" (header ui_content "content-length"))
          (string_of_int (String.length text));
        let multipart_body =
          "--bnd\r\n\
           Content-Disposition: form-data; name=\"file\"; \
           filename=\"ui-upload.txt\"\r\n\
           Content-Type: text/plain\r\n\
           \r\n\
           uploaded via ui\r\n\
           --bnd--\r\n"
        in
        let upload =
          request
            ~headers:
              (("Content-Type", "multipart/form-data; boundary=bnd") :: auth)
            ~body:multipart_body "POST" "/upload" ()
        in
        check_equal "ui upload status" (string_of_int upload.status) "303";
        let uploaded_location =
          Option.value ~default:"" (header upload "location")
        in
        check "ui upload redirect"
          (starts_with ~prefix:"/" uploaded_location
          && not (starts_with ~prefix:"/objects/" uploaded_location))
          uploaded_location;
        let list_after_upload = request ~headers:auth "GET" "/" () in
        check "ui list shows upload"
          (find_substring list_after_upload.body "ui-upload.txt" 0 <> None)
          "upload missing";
        let uploaded_id =
          match String.rindex_opt uploaded_location '/' with
          | Some i ->
              String.sub uploaded_location (i + 1)
                (String.length uploaded_location - i - 1)
          | None -> failwith "bad upload location"
        in
        check "ui upload bare id" (String.length uploaded_id = 32) uploaded_id;
        let deleted =
          request ~headers:auth "POST" ("/" ^ uploaded_id ^ "/delete") ()
        in
        check_equal "ui delete status" (string_of_int deleted.status) "303";
        let list_after_delete = request ~headers:auth "GET" "/" () in
        check "ui list hides deleted upload"
          (find_substring list_after_delete.body "ui-upload.txt" 0 = None)
          "deleted object still listed";
        let logout =
          request
            ~headers:
              (auth @ [ ("Content-Type", "application/x-www-form-urlencoded") ])
            ~body:"" "POST" "/logout" ()
        in
        check_equal "ui logout status" (string_of_int logout.status) "303";
        check_equal "ui logout location"
          (Option.value ~default:"" (header logout "location"))
          "/login";
        let after_logout = request ~headers:auth "GET" "/" () in
        check_equal "ui logged out redirect"
          (string_of_int after_logout.status)
          "303";
        check_equal "ui logged out location"
          (Option.value ~default:"" (header after_logout "location"))
          "/login")
  in
  run "range streaming" test_range_streaming;
  run "ui" test_ui;
  if !failures = [] then
    Printf.printf "all %d streaming tests passed\n" !tests_run
  else begin
    List.rev !failures |> List.iter (fun f -> Printf.eprintf "FAIL: %s\n" f);
    Printf.eprintf "%d/%d streaming tests failed\n" (List.length !failures)
      !tests_run;
    exit 1
  end
