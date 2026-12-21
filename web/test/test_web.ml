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
      ("discstore-web-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key () =
  match Sys.getenv_opt "DISCSTORE_MASTER_KEY" with
  | Some key -> key
  | None -> failwith "DISCSTORE_MASTER_KEY must be set for tests"

let patterned_bytes len pattern =
  let plen = String.length pattern in
  String.init len (fun i -> pattern.[i mod plen])

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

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
  let buffer = Buffer.create 256 in
  Printf.bprintf buffer "%s %s HTTP/1.1\r\n" meth path;
  List.iter
    (fun (name, value) -> Printf.bprintf buffer "%s: %s\r\n" name value)
    (List.rev headers);
  Buffer.add_string buffer "\r\n";
  Buffer.add_string buffer body;
  Buffer.contents buffer

let json_body fields = Yojson.Basic.to_string (`Assoc fields)
let json_member json name = Yojson.Basic.Util.member name json

let json_string json name =
  match json_member json name with
  | `String s -> s
  | _ -> failwith ("missing string field " ^ name)

let json_int json name =
  match json_member json name with
  | `Int n -> n
  | _ -> failwith ("missing int field " ^ name)

let json_bool json name =
  match json_member json name with
  | `Bool b -> b
  | _ -> failwith ("missing bool field " ^ name)

let json_list json name =
  match json_member json name with
  | `List items -> items
  | _ -> failwith ("missing list field " ^ name)

let bearer token = [ ("Authorization", "Bearer " ^ token) ]

type requester =
  ?headers:(string * string) list ->
  ?body:string ->
  string ->
  string ->
  unit ->
  response

let login (request : requester) username password =
  request
    ~headers:[ ("Content-Type", "application/json") ]
    ~body:
      (json_body
         [ ("username", `String username); ("password", `String password) ])
    "POST" "/login" ()

let json_request (request : requester) ?(headers = []) meth path fields =
  request
    ~headers:(headers @ [ ("Content-Type", "application/json") ])
    ~body:(Yojson.Basic.to_string (`Assoc fields))
    meth path ()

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
  let raw_partial env port meth path headers full_len body =
    Eio.Switch.run @@ fun sw ->
    let flow =
      Eio.Net.connect ~sw env#net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    in
    let headers =
      ("Host", "127.0.0.1") :: ("Connection", "close")
      :: ("Content-Length", string_of_int full_len)
      :: headers
    in
    let buffer = Buffer.create 256 in
    Printf.bprintf buffer "%s %s HTTP/1.1\r\n" meth path;
    List.iter
      (fun (name, value) -> Printf.bprintf buffer "%s: %s\r\n" name value)
      (List.rev headers);
    Buffer.add_string buffer "\r\n";
    Buffer.add_string buffer body;
    Eio.Flow.copy_string (Buffer.contents buffer) flow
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
            pack_enabled = true;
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
                 ~guild_id:"guild-test" ~channel_id:"chan-test" ());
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
              (fun () -> f request port api)))
  in
  let test_password () =
    let hash = Password.hash "secret" in
    check "password bcrypt prefix" (starts_with ~prefix:"$2b$12$" hash) hash;
    check "password length" (String.length hash = 60) "length";
    check "password verify" (Password.verify ~hash "secret") "verify failed";
    check "password wrong"
      (not (Password.verify ~hash "other"))
      "wrong accepted";
    check "password needs_rehash false"
      (not (Password.needs_rehash hash))
      "fresh hash needs rehash";
    check "password needs_rehash cost"
      (Password.needs_rehash
         "$2b$10$abcdefghijklmnopqrstuu_byCG3zY1GIXMyxfivm.ClDiInHzxjiq")
      "old cost should need rehash";
    check "password known vector"
      (Password.verify
         ~hash:"$2b$04$abcdefghijklmnopqrstuubyCG3zY1GIXMyxfivm.ClDiInHzxjiq" "")
      "known bcrypt vector failed";
    check "password needs_rehash old"
      (Password.needs_rehash
         "$2b$04$abcdefghijklmnopqrstuubyCG3zY1GIXMyxfivm.ClDiInHzxjiq")
      "cost 4 should need rehash"
  in
  let test_error_handling () =
    let reply : Api.reply =
      Api.store_error_reply (Store.Error "/secret/path sqlite failed")
    in
    check "internal error status"
      (reply.status = `Internal_server_error)
      "expected internal server error";
    check "internal error generic"
      (reply.body = "{\"error\":\"internal server error\"}")
      reply.body;
    check "internal error hides details"
      (find_substring reply.body "/secret/path" 0 = None)
      reply.body
  in
  let test_auth () =
    with_server "auth" (fun request _port _api ->
        let bad = login request "admin" "wrong" in
        check "bad password rejected" (bad.status = 401)
          ("status " ^ string_of_int bad.status);
        let unknown = login request "nobody" "admin-pass" in
        check "unknown user rejected" (unknown.status = 401)
          ("status " ^ string_of_int unknown.status);
        let oversized =
          request
            ~headers:
              [
                ("Content-Type", "application/json");
                ("Content-Length", "100000");
              ]
            "POST" "/login" ()
        in
        check "oversized JSON rejected" (oversized.status = 413)
          ("status " ^ string_of_int oversized.status);
        let still_alive = request "GET" "/status" () in
        check_equal "server alive after oversized body"
          (string_of_int still_alive.status)
          "200";
        let logged_in = login request "admin" "admin-pass" in
        check_equal "login status" (string_of_int logged_in.status) "200";
        let json = Yojson.Basic.from_string logged_in.body in
        let token = json_string json "token" in
        check "login token nonempty" (token <> "") "empty token";
        let user = json_member json "user" in
        check_equal "login role" (json_string user "role") "admin";
        let cookie = Option.value ~default:"" (header logged_in "set-cookie") in
        check "cookie HttpOnly"
          (starts_with ~prefix:"discstore_session=" cookie
          && String.contains cookie 'H')
          cookie;
        check "cookie HttpOnly exact"
          (find_substring cookie "HttpOnly" 0 <> None)
          cookie;
        check "cookie SameSite Lax"
          (find_substring cookie "SameSite=Lax" 0 <> None)
          cookie;
        check "cookie Path" (find_substring cookie "Path=/" 0 <> None) cookie;
        check "cookie not secure"
          (find_substring cookie "Secure" 0 = None)
          cookie;
        let anonymous = request "GET" "/objects" () in
        check "objects require auth" (anonymous.status = 401)
          ("status " ^ string_of_int anonymous.status);
        let authed = request ~headers:(bearer token) "GET" "/objects" () in
        check_equal "bearer session" (string_of_int authed.status) "200";
        let by_cookie =
          request
            ~headers:[ ("Cookie", "discstore_session=" ^ token) ]
            "GET" "/objects" ()
        in
        check_equal "cookie session" (string_of_int by_cookie.status) "200";
        let status = request "GET" "/status" () in
        check_equal "status ok" (string_of_int status.status) "200";
        let logged_out = request ~headers:(bearer token) "POST" "/logout" () in
        check_equal "logout status" (string_of_int logged_out.status) "204";
        let after_logout =
          request ~headers:(bearer token) "GET" "/objects" ()
        in
        check "logged out token rejected"
          (after_logout.status = 401)
          ("status " ^ string_of_int after_logout.status);
        let registered =
          json_request request "POST" "/register"
            [ ("username", `String "newuser"); ("password", `String "newpass") ]
        in
        check "closed registration"
          (registered.status >= 400 && registered.status < 500)
          ("status " ^ string_of_int registered.status);
        let new_login = login request "newuser" "newpass" in
        check "closed registration no login" (new_login.status = 401)
          ("status " ^ string_of_int new_login.status))
  in
  let test_admin_and_keys () =
    with_server "admin" (fun request _port _api ->
        let admin_login = login request "admin" "admin-pass" in
        let admin_json = Yojson.Basic.from_string admin_login.body in
        let admin_token = json_string admin_json "token" in
        let admin_id = json_string (json_member admin_json "user") "id" in
        let created =
          json_request request ~headers:(bearer admin_token) "POST"
            "/admin/users"
            [
              ("username", `String "alice");
              ("password", `String "alice-pass");
              ("role", `String "user");
            ]
        in
        check_equal "create user" (string_of_int created.status) "201";
        let alice_json = Yojson.Basic.from_string created.body in
        let alice_id = json_string alice_json "id" in
        check_equal "create user role" (json_string alice_json "role") "user";
        check "user no password hash"
          (json_member alice_json "password_hash" = `Null)
          "password hash leaked";
        let duplicate =
          json_request request ~headers:(bearer admin_token) "POST"
            "/admin/users"
            [ ("username", `String "alice"); ("password", `String "x") ]
        in
        check "duplicate user conflict" (duplicate.status = 409)
          ("status " ^ string_of_int duplicate.status);
        let users =
          request ~headers:(bearer admin_token) "GET" "/admin/users" ()
        in
        check_equal "list users" (string_of_int users.status) "200";
        let users_json = Yojson.Basic.from_string users.body in
        check "users list contains alice"
          (List.exists
             (fun u -> json_string u "username" = "alice")
             (json_list users_json "users"))
          "alice missing";
        let alice_login = login request "alice" "alice-pass" in
        check_equal "alice login" (string_of_int alice_login.status) "200";
        let alice_json_login = Yojson.Basic.from_string alice_login.body in
        let alice_token = json_string alice_json_login "token" in
        let forbidden_users =
          request ~headers:(bearer alice_token) "GET" "/admin/users" ()
        in
        check "normal user admin users forbidden"
          (forbidden_users.status = 403)
          ("status " ^ string_of_int forbidden_users.status);
        let forbidden_create =
          request
            ~headers:
              (bearer alice_token @ [ ("Content-Type", "application/json") ])
            ~body:
              (json_body
                 [ ("username", `String "bob"); ("password", `String "bob") ])
            "POST" "/admin/users" ()
        in
        check "normal user create forbidden"
          (forbidden_create.status = 403)
          ("status " ^ string_of_int forbidden_create.status);
        let forbidden_usage =
          request ~headers:(bearer alice_token) "GET" "/admin/usage" ()
        in
        check "normal user admin usage forbidden"
          (forbidden_usage.status = 403)
          ("status " ^ string_of_int forbidden_usage.status);
        let forbidden_keys =
          request ~headers:(bearer alice_token) "GET" "/admin/keys" ()
        in
        check "normal user admin keys forbidden"
          (forbidden_keys.status = 403)
          ("status " ^ string_of_int forbidden_keys.status);
        let forbidden_key_create =
          request
            ~headers:
              (bearer alice_token @ [ ("Content-Type", "application/json") ])
            ~body:(json_body [ ("user_id", `String alice_id) ])
            "POST" "/admin/keys" ()
        in
        check "normal user key create forbidden"
          (forbidden_key_create.status = 403)
          ("status " ^ string_of_int forbidden_key_create.status);
        let key_created =
          json_request request ~headers:(bearer admin_token) "POST"
            "/admin/keys"
            [ ("user_id", `String alice_id); ("label", `String "cli") ]
        in
        check_equal "create key" (string_of_int key_created.status) "201";
        let key_json = Yojson.Basic.from_string key_created.body in
        let raw_key = json_string key_json "key" in
        let key_id = json_string key_json "id" in
        check "raw key prefix" (starts_with ~prefix:"dsk_" raw_key) raw_key;
        check "key no hash"
          (json_member key_json "key_hash" = `Null)
          "hash leaked";
        check "key label" (json_string key_json "label" = "cli") "label";
        let key_objects =
          request ~headers:(bearer raw_key) "GET" "/objects" ()
        in
        check_equal "api key auth" (string_of_int key_objects.status) "200";
        let keys =
          request ~headers:(bearer admin_token) "GET" "/admin/keys" ()
        in
        check_equal "list keys" (string_of_int keys.status) "200";
        let keys_json = Yojson.Basic.from_string keys.body in
        check "listed key has no hash"
          (List.for_all
             (fun k -> json_member k "key_hash" = `Null)
             (json_list keys_json "keys"))
          "key hash leaked";
        let revoked =
          request ~headers:(bearer admin_token) "POST"
            ("/admin/keys/" ^ key_id ^ "/revoke")
            ()
        in
        check_equal "revoke key" (string_of_int revoked.status) "200";
        let revoked_json = Yojson.Basic.from_string revoked.body in
        check "revoked flag" (json_bool revoked_json "revoked") "not revoked";
        let after_revoke =
          request ~headers:(bearer raw_key) "GET" "/objects" ()
        in
        check "revoked key rejected"
          (after_revoke.status = 401)
          ("status " ^ string_of_int after_revoke.status);
        let deleted =
          request ~headers:(bearer admin_token) "DELETE"
            ("/admin/users/" ^ alice_id)
            ()
        in
        check_equal "delete user" (string_of_int deleted.status) "204";
        let alice_after = login request "alice" "alice-pass" in
        check "deleted user cannot login" (alice_after.status = 401)
          ("status " ^ string_of_int alice_after.status);
        let keys_after =
          request ~headers:(bearer admin_token) "GET" "/admin/keys" ()
        in
        let keys_after_json = Yojson.Basic.from_string keys_after.body in
        check "deleted user keys removed"
          (List.for_all
             (fun k -> json_string k "user_id" <> alice_id)
             (json_list keys_after_json "keys"))
          "key for deleted user remains";
        ignore admin_id)
  in
  let test_objects () =
    with_server "objects" (fun request _port api ->
        let admin_login = login request "admin" "admin-pass" in
        let admin_token =
          json_string (Yojson.Basic.from_string admin_login.body) "token"
        in
        let uploading =
          request
            ~headers:
              (bearer admin_token
              @ [
                  ("Content-Type", "application/octet-stream");
                  ("X-Object-Name", "hello.txt");
                ])
            ~body:"hello world" "POST" "/objects" ()
        in
        check_equal "upload object" (string_of_int uploading.status) "201";
        let obj = Yojson.Basic.from_string uploading.body in
        let id = json_string obj "id" in
        check_equal "upload name" (json_string obj "name") "hello.txt";
        check "upload size" (json_int obj "size" = 11) "size";
        check_equal "upload hash"
          (json_string obj "whole_hash")
          (Crypto.blake2b_256 "hello world");
        let multipart_body =
          "--bnd\r\n\
           Content-Disposition: form-data; name=\"file\"; \
           filename=\"multi.txt\"\r\n\
           Content-Type: text/plain\r\n\
           \r\n\
           multipart bytes\r\n\
           --bnd--\r\n"
        in
        let multipart =
          request
            ~headers:
              (bearer admin_token
              @ [ ("Content-Type", "multipart/form-data; boundary=bnd") ])
            ~body:multipart_body "POST" "/objects?name=query-ignored" ()
        in
        check_equal "upload multipart" (string_of_int multipart.status) "201";
        let multipart_obj = Yojson.Basic.from_string multipart.body in
        check_equal "multipart filename"
          (json_string multipart_obj "name")
          "multi.txt";
        let multipart_id = json_string multipart_obj "id" in
        let downloaded =
          request ~headers:(bearer admin_token) "GET"
            ("/objects/" ^ multipart_id ^ "/content")
            ()
        in
        check_equal "download multipart status"
          (string_of_int downloaded.status)
          "200";
        check_equal "download multipart bytes" downloaded.body "multipart bytes";
        let page0 =
          request ~headers:(bearer admin_token) "GET"
            "/objects?limit=1&offset=0" ()
        in
        check_equal "list page 0" (string_of_int page0.status) "200";
        let page0_json = Yojson.Basic.from_string page0.body in
        check "list page limit" (json_int page0_json "limit" = 1) "limit";
        check "list page total" (json_int page0_json "total" = 2) "total";
        let page0_objects = json_list page0_json "objects" in
        check "list page len" (List.length page0_objects = 1) "len";
        let page1 =
          request ~headers:(bearer admin_token) "GET"
            "/objects?limit=1&offset=1" ()
        in
        let page1_json = Yojson.Basic.from_string page1.body in
        let page1_objects = json_list page1_json "objects" in
        check "pagination distinct"
          (json_string (List.hd page0_objects) "id"
          <> json_string (List.hd page1_objects) "id")
          "pages overlap";
        let metadata =
          request ~headers:(bearer admin_token) "GET" ("/objects/" ^ id) ()
        in
        check_equal "metadata status" (string_of_int metadata.status) "200";
        let metadata_json = Yojson.Basic.from_string metadata.body in
        check_equal "metadata name"
          (json_string metadata_json "name")
          "hello.txt";
        check "metadata no wrapped key"
          (json_member metadata_json "wrapped_key" = `Null)
          "wrapped key leaked";
        check "metadata chunks"
          (List.length (json_list metadata_json "chunks") > 0)
          "no chunks";
        let content =
          request ~headers:(bearer admin_token) "GET"
            ("/objects/" ^ id ^ "/content")
            ()
        in
        check_equal "content status" (string_of_int content.status) "200";
        check_equal "content bytes" content.body "hello world";
        check "no redirect" (header content "location" = None) "redirected";
        check "download content type"
          (Option.value ~default:"" (header content "content-type")
          = "application/octet-stream")
          "content type";
        let blob_dir = (Api.store api |> Store.Local.config).blob_dir in
        let moved = blob_dir ^ ".moved" in
        Sys.rename blob_dir moved;
        Fun.protect
          ~finally:(fun () -> Sys.rename moved blob_dir)
          (fun () ->
            let catalog_only =
              request ~headers:(bearer admin_token) "GET" "/objects" ()
            in
            check_equal "listing without blobs"
              (string_of_int catalog_only.status)
              "200";
            let meta_only =
              request ~headers:(bearer admin_token) "GET" ("/objects/" ^ id) ()
            in
            check_equal "metadata without blobs"
              (string_of_int meta_only.status)
              "200");
        let deleted =
          request ~headers:(bearer admin_token) "DELETE" ("/objects/" ^ id) ()
        in
        check_equal "delete object" (string_of_int deleted.status) "204";
        let after_delete =
          request ~headers:(bearer admin_token) "GET" ("/objects/" ^ id) ()
        in
        check "metadata gone"
          (after_delete.status = 404)
          ("status " ^ string_of_int after_delete.status);
        let content_gone =
          request ~headers:(bearer admin_token) "GET"
            ("/objects/" ^ id ^ "/content")
            ()
        in
        check "content gone"
          (content_gone.status = 404)
          ("status " ^ string_of_int content_gone.status);
        let list_after =
          request ~headers:(bearer admin_token) "GET" "/objects" ()
        in
        let list_after_json = Yojson.Basic.from_string list_after.body in
        check "list after delete" (json_int list_after_json "total" = 1) "total")
  in
  let test_upload_sessions () =
    with_server "sessions" (fun request port _api ->
        let admin_login = login request "admin" "admin-pass" in
        let admin_token =
          json_string (Yojson.Basic.from_string admin_login.body) "token"
        in
        let created =
          json_request request ~headers:(bearer admin_token) "POST"
            "/upload-sessions"
            [ ("name", `String "resume.bin") ]
        in
        check_equal "create upload session" (string_of_int created.status) "201";
        let session_json = Yojson.Basic.from_string created.body in
        let session_id = json_string session_json "id" in
        check "initial offset"
          (json_int session_json "acknowledged_offset" = 0)
          "offset";
        let data = patterned_bytes 100_000 "resume-session-data-" in
        let part1 = String.sub data 0 40_000 in
        let part2 = String.sub data 40_000 60_000 in
        let put1 =
          request
            ~headers:
              (bearer admin_token
              @ [ ("Content-Type", "application/octet-stream") ])
            ~body:part1 "PUT"
            ("/upload-sessions/" ^ session_id ^ "?offset=0")
            ()
        in
        check_equal "upload part1" (string_of_int put1.status) "200";
        let put1_json = Yojson.Basic.from_string put1.body in
        check "acknowledged part1"
          (json_int put1_json "acknowledged_offset" = 40_000)
          "ack offset";
        raw_partial env port "PUT"
          ("/upload-sessions/" ^ session_id ^ "?offset=40000")
          (bearer admin_token @ [ ("Content-Type", "application/octet-stream") ])
          (String.length part2) (String.sub part2 0 128);
        Eio.Time.sleep env#clock 0.05;
        let status_after_drop =
          request ~headers:(bearer admin_token) "GET"
            ("/upload-sessions/" ^ session_id)
            ()
        in
        check_equal "session status after disconnect"
          (string_of_int status_after_drop.status)
          "200";
        let status_json = Yojson.Basic.from_string status_after_drop.body in
        check "offset unchanged after disconnect"
          (json_int status_json "acknowledged_offset" = 40_000)
          "offset advanced on disconnect";
        let wrong_offset =
          request ~headers:(bearer admin_token) ~body:"bad" "PUT"
            ("/upload-sessions/" ^ session_id ^ "?offset=0")
            ()
        in
        check "wrong offset conflict"
          (wrong_offset.status = 409)
          ("status " ^ string_of_int wrong_offset.status);
        let conflict_json = Yojson.Basic.from_string wrong_offset.body in
        check "conflict reports acknowledged offset"
          (json_int conflict_json "acknowledged_offset" = 40_000)
          "conflict offset";
        let put2 =
          request ~headers:(bearer admin_token) ~body:part2 "PUT"
            ("/upload-sessions/" ^ session_id ^ "?offset=40000")
            ()
        in
        check_equal "resume upload" (string_of_int put2.status) "200";
        let put2_json = Yojson.Basic.from_string put2.body in
        check "acknowledged complete upload"
          (json_int put2_json "acknowledged_offset" = 100_000)
          "final offset";
        let complete =
          request ~headers:(bearer admin_token) "POST"
            ("/upload-sessions/" ^ session_id ^ "/complete")
            ()
        in
        check_equal "complete upload session"
          (string_of_int complete.status)
          "201";
        let obj = Yojson.Basic.from_string complete.body in
        check_equal "completed name" (json_string obj "name") "resume.bin";
        check "completed size" (json_int obj "size" = 100_000) "size";
        let obj_id = json_string obj "id" in
        let gone =
          request ~headers:(bearer admin_token) "GET"
            ("/upload-sessions/" ^ session_id)
            ()
        in
        check "session gone after complete" (gone.status = 404)
          ("status " ^ string_of_int gone.status);
        let downloaded =
          request ~headers:(bearer admin_token) "GET"
            ("/objects/" ^ obj_id ^ "/content")
            ()
        in
        check_equal "completed download status"
          (string_of_int downloaded.status)
          "200";
        check_equal "completed download bytes" downloaded.body data)
  in
  let test_usage () =
    with_server "usage" (fun request _port api ->
        let admin_login = login request "admin" "admin-pass" in
        let admin_token =
          json_string (Yojson.Basic.from_string admin_login.body) "token"
        in
        let before =
          request ~headers:(bearer admin_token) "GET" "/admin/usage" ()
        in
        check_equal "usage before" (string_of_int before.status) "200";
        let before_json = Yojson.Basic.from_string before.body in
        check "usage starts at zero"
          (json_int before_json "total_used_bytes" = 0)
          "usage not zero";
        let data = patterned_bytes 250_000 "usage-data-" in
        let uploaded =
          request
            ~headers:
              (bearer admin_token
              @ [ ("Content-Type", "application/octet-stream") ])
            ~body:data "POST" "/objects?name=usage.bin" ()
        in
        check_equal "usage upload" (string_of_int uploaded.status) "201";
        let uploaded_json = Yojson.Basic.from_string uploaded.body in
        let uploaded_size = json_int uploaded_json "size" in
        check "uploaded full size" (uploaded_size = 250_000) "size";
        let after =
          request ~headers:(bearer admin_token) "GET" "/admin/usage" ()
        in
        check_equal "usage after" (string_of_int after.status) "200";
        let after_json = Yojson.Basic.from_string after.body in
        let volumes = json_list after_json "volumes" in
        let volume =
          List.find (fun v -> json_string v "id" = "vol-test") volumes
        in
        let used = json_int volume "used_bytes" in
        check "usage reflects stored bytes" (used > 0)
          ("used_bytes=" ^ string_of_int used);
        let catalog_used =
          Store.Local.volumes (Api.store api)
          |> List.find (fun (v : Catalog.volume) -> v.id = "vol-test")
          |> fun (v : Catalog.volume) -> v.used_bytes
        in
        check "usage matches catalog" (used = catalog_used)
          (Printf.sprintf "catalog=%d usage=%d" catalog_used used);
        let guilds = json_list after_json "guilds" in
        let guild =
          List.find (fun g -> json_string g "guild_id" = "guild-test") guilds
        in
        check "guild usage matches volume"
          (json_int guild "used_bytes" = used)
          "guild usage mismatch";
        check "total usage matches volume"
          (json_int after_json "total_used_bytes" = used)
          "total usage mismatch")
  in
  let contains s sub = find_substring s sub 0 <> None in
  let metric_value body name =
    String.split_on_char '\n' body
    |> List.find_map (fun line ->
        let prefix = name ^ " " in
        if starts_with ~prefix line then
          float_of_string_opt
            (String.sub line (String.length prefix)
               (String.length line - String.length prefix))
        else None)
  in
  let test_metrics_and_logs () =
    let lines = ref [] in
    Log.set_sink (fun line -> lines := line :: !lines);
    Fun.protect ~finally:Log.reset_sink (fun () ->
        with_server "metrics" (fun request _port _api ->
            let anonymous = request "GET" "/metrics" () in
            check_equal "metrics requires auth"
              (string_of_int anonymous.status)
              "401";
            let admin_login = login request "admin" "admin-pass" in
            let admin_token =
              json_string (Yojson.Basic.from_string admin_login.body) "token"
            in
            let before =
              request ~headers:(bearer admin_token) "GET" "/metrics" ()
            in
            check_equal "metrics status" (string_of_int before.status) "200";
            check "metrics content type"
              (match header before "content-type" with
              | Some value -> starts_with ~prefix:"text/plain" value
              | None -> false)
              "content type";
            List.iter
              (fun series ->
                check ("metrics has " ^ series)
                  (contains before.body series)
                  before.body)
              [
                "# TYPE discstore_objects gauge";
                "discstore_chunks ";
                "discstore_locations ";
                "discstore_stored_bytes ";
                "discstore_used_bytes_total ";
                "discstore_volume_healthy{guild=\"guild-test\",volume=\"vol-test\"} \
                 1";
                "discstore_volume_used_bytes{";
                "# TYPE discstore_http_requests_total counter";
                "discstore_http_requests_total{status=\"401\"}";
              ];
            let objects_before =
              Option.value ~default:(-1.0)
                (metric_value before.body "discstore_objects")
            in
            let uploaded =
              request
                ~headers:
                  (bearer admin_token
                  @ [ ("Content-Type", "application/octet-stream") ])
                ~body:(patterned_bytes 10_000 "metrics-")
                "POST" "/objects?name=metrics.bin&token=secret-query" ()
            in
            check_equal "metrics upload" (string_of_int uploaded.status) "201";
            let after =
              request ~headers:(bearer admin_token) "GET" "/metrics" ()
            in
            let objects_after =
              Option.value ~default:(-1.0)
                (metric_value after.body "discstore_objects")
            in
            check "metrics objects increment"
              (objects_after = objects_before +. 1.0)
              (Printf.sprintf "before=%f after=%f" objects_before objects_after);
            check "metrics counts 201"
              (contains after.body
                 "discstore_http_requests_total{status=\"201\"}")
              after.body;
            let request_logs =
              List.rev !lines
              |> List.filter_map (fun line ->
                  match Yojson.Basic.from_string line with
                  | json when json_string json "event" = "http_request" ->
                      Some (line, json)
                  | _ -> None
                  | exception _ ->
                      fail "log line is json" line;
                      None)
            in
            check "request logs emitted"
              (List.length request_logs >= 4)
              (string_of_int (List.length request_logs));
            List.iter
              (fun (line, json) ->
                check "log has ts" (json_string json "ts" <> "") line;
                check "log has level" (json_string json "level" = "info") line;
                check "log has method" (json_string json "method" <> "") line;
                check "log has status" (json_int json "status" > 0) line;
                check "log has duration"
                  (match json_member json "duration_ms" with
                  | `Float _ | `Int _ -> true
                  | _ -> false)
                  line;
                check "log has no query" (not (contains line "?")) line;
                check "log has no secrets"
                  (not
                     (contains line "secret-query"
                     || contains line admin_token || contains line "admin-pass"
                     ))
                  line)
              request_logs;
            check "upload logged"
              (List.exists
                 (fun (_, json) ->
                   json_string json "path" = "/objects"
                   && json_string json "method" = "POST"
                   && json_int json "status" = 201)
                 request_logs)
              "missing upload log"))
  in
  let test_admin_page () =
    with_server "admin-page" (fun request _port api ->
        let admin_login = login request "admin" "admin-pass" in
        let admin_token =
          json_string (Yojson.Basic.from_string admin_login.body) "token"
        in
        Catalog.set_volume_health (Api.catalog api) ~id:"vol-test"
          ~health:"unhealthy";
        let page = request ~headers:(bearer admin_token) "GET" "/admin" () in
        check_equal "admin page status" (string_of_int page.status) "200";
        check "admin page shows volume"
          (contains page.body "vol-test")
          page.body;
        check "admin page shows unhealthy"
          (contains page.body "<strong>unhealthy</strong>")
          page.body;
        check "admin page shows total" (contains page.body "Total: ") page.body;
        let metrics =
          request ~headers:(bearer admin_token) "GET" "/metrics" ()
        in
        check "metrics reflect unhealthy"
          (contains metrics.body
             "discstore_volume_healthy{guild=\"guild-test\",volume=\"vol-test\"} \
              0")
          metrics.body;
        let anonymous = request "GET" "/admin" () in
        check "admin page needs login"
          (anonymous.status = 303 || anonymous.status = 302)
          (string_of_int anonymous.status))
  in
  run "password" test_password;
  run "error handling" test_error_handling;
  run "auth" test_auth;
  run "admin and keys" test_admin_and_keys;
  run "objects" test_objects;
  run "upload sessions" test_upload_sessions;
  run "usage" test_usage;
  run "metrics and logs" test_metrics_and_logs;
  run "admin page" test_admin_page;
  if !failures = [] then Printf.printf "all %d web tests passed\n" !tests_run
  else begin
    List.rev !failures |> List.iter (fun f -> Printf.eprintf "FAIL: %s\n" f);
    Printf.eprintf "%d/%d web tests failed\n" (List.length !failures) !tests_run;
    exit 1
  end
