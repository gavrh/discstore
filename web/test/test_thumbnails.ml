open Discstore
open Discstore_web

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
      ("discstore-thumb-web-test-" ^ label ^ "-" ^ Crypto.random_hex 6)
  in
  mkdir_p dir;
  dir

let master_key () =
  match Sys.getenv_opt "DISCSTORE_MASTER_KEY" with
  | Some key -> key
  | None -> failwith "DISCSTORE_MASTER_KEY must be set for tests"

let png_fixture =
  match
    Crypto.hex_decode
      "89504e470d0a1a0a0000000d49484452000000040000000301030000008e3a3c85000000206348524d00007a26000080840000fa00000080e8000075300000ea6000003a98000017709cba513c00000003504c5445ffa500ca92419b0000000774494d4507ea0c15010431ed4c77e10000002574455874646174653a63726561746500323032362d31322d32315430313a30343a34392b30303a3030d04532450000002574455874646174653a6d6f6469667900323032362d31322d32315430313a30343a34392b30303a3030a1188af90000002874455874646174653a74696d657374616d7000323032362d31322d32315430313a30343a34392b30303a3030f60dab260000000b4944415408d763600001000006000166f4c96c0000000049454e44ae426082"
  with
  | Result.Ok data -> data
  | Result.Error message -> failwith message

let webp_magic data =
  String.length data >= 12
  && String.sub data 0 4 = "RIFF"
  && String.sub data 8 4 = "WEBP"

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

type requester =
  ?headers:(string * string) list ->
  ?body:string ->
  string ->
  string ->
  unit ->
  response

let () =
  Unix.putenv Config.admin_password_env "admin-pass";
  Eio_main.run @@ fun env ->
  let request env port ?(headers = []) ?(body = "") meth path () =
    Eio.Switch.run @@ fun sw ->
    let flow =
      Eio.Net.connect ~sw env#net
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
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
        let base = Config.default ~data_dir:dir ~master_key:(master_key ()) () in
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
              (Store.Local.volume_add (Api.store api) ~id:"vol-test" ());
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
              (fun () -> f config request api)))
  in
  let login (request : requester) username password =
    request
      ~headers:[ ("Content-Type", "application/json") ]
      ~body:
        (Yojson.Basic.to_string
           (`Assoc
              [
                ("username", `String username);
                ("password", `String password);
              ]))
      "POST" "/login" ()
  in
  let token_of response =
    match
      Yojson.Basic.Util.member "token"
        (Yojson.Basic.from_string response.body)
    with
    | `String token -> token
    | _ -> failwith "missing token"
  in
  let cookie_of response =
    match header response "set-cookie" with
    | None -> failwith "missing set-cookie"
    | Some value -> (
        match String.index_opt value ';' with
        | Some i -> String.sub value 0 i
        | None -> value)
  in
  let upload (request : requester) headers name body =
    let response =
      request
        ~headers:(("Content-Type", "application/octet-stream") :: headers)
        ~body "POST" ("/objects?name=" ^ name) ()
    in
    check_equal ("upload " ^ name) (string_of_int response.status) "201";
    match
      Yojson.Basic.Util.member "id"
        (Yojson.Basic.from_string response.body)
    with
    | `String id -> id
    | _ -> failwith ("missing id for " ^ name)
  in
  let test_thumb () =
    with_server "thumb" (fun _config request api ->
        let admin_login = login request "admin" "admin-pass" in
        check_equal "admin login" (string_of_int admin_login.status) "200";
        let admin_token = token_of admin_login in
        let admin_headers = [ ("Authorization", "Bearer " ^ admin_token) ] in
        let id = upload request admin_headers "pic.png" png_fixture in
        let pending = upload request admin_headers "pending.txt" "no preview" in
        let backend = Api.backend api in
        check "upload response includes preview"
          ((match
              Catalog.get_object (Api.catalog api) id
            with
           | Some obj -> obj.Catalog.preview_ref <> None
           | None -> false))
          "upload did not generate preview";
        check "preview stored on upload"
          (Backend.get_preview backend id <> None)
          "preview missing after upload";
        let anonymous =
          request "GET" ("/objects/" ^ id ^ "/thumb") ()
        in
        check_equal "thumb requires auth"
          (string_of_int anonymous.status)
          "401";
        let created_user =
          request
            ~headers:(admin_headers @ [ ("Content-Type", "application/json") ])
            ~body:
              (Yojson.Basic.to_string
                 (`Assoc
                    [
                      ("username", `String "alice");
                      ("password", `String "alice-pass");
                      ("role", `String "user");
                    ]))
            "POST" "/admin/users" ()
        in
        check_equal "create other user"
          (string_of_int created_user.status)
          "201";
        let alice_token = token_of (login request "alice" "alice-pass") in
        let forbidden =
          request
            ~headers:[ ("Authorization", "Bearer " ^ alice_token) ]
            "GET" ("/objects/" ^ id ^ "/thumb") ()
        in
        check_equal "thumb forbidden for other user"
          (string_of_int forbidden.status)
          "403";
        let thumb =
          request ~headers:admin_headers "GET"
            ("/objects/" ^ id ^ "/thumb") ()
        in
        check_equal "thumb status" (string_of_int thumb.status) "200";
        check_equal "thumb content type"
          (Option.value ~default:"" (header thumb "content-type"))
          "image/webp";
        check "thumb body is webp" (webp_magic thumb.body) "not webp";
        check_equal "thumb matches stored preview" thumb.body
          (Option.value ~default:""
             (Backend.get_preview (Api.backend api) id));
        let head =
          request ~headers:admin_headers "HEAD"
            ("/objects/" ^ id ^ "/thumb") ()
        in
        check_equal "thumb head status" (string_of_int head.status) "200";
        check_equal "thumb head content type"
          (Option.value ~default:"" (header head "content-type"))
          "image/webp";
        check_equal "thumb head no body" head.body "";
        check_equal "thumb head content length"
          (Option.value ~default:"" (header head "content-length"))
          (string_of_int (String.length thumb.body));
        let missing =
          request ~headers:admin_headers "GET"
            ("/objects/" ^ pending ^ "/thumb") ()
        in
        check_equal "thumb missing preview"
          (string_of_int missing.status)
          "404";
        let cookie = cookie_of admin_login in
        let page_before =
          request
            ~headers:[ ("Cookie", cookie) ]
            "GET" "/" ()
        in
        check_equal "list before preview" (string_of_int page_before.status) "200";
        check "list has preview img"
          (find_substring page_before.body
             ("src=\"/objects/" ^ id ^ "/thumb\" alt=\"pic.png\"")
             0
          <> None)
          page_before.body;
        check "list omits img without preview"
          (find_substring page_before.body
             ("src=\"/objects/" ^ pending ^ "/thumb\"")
             0
          = None)
          page_before.body);
  in
  run "thumbnails" test_thumb;
  if !failures = [] then Printf.printf "all %d thumbnail web tests passed\n" !tests_run
  else begin
    List.rev !failures |> List.iter (fun f -> Printf.eprintf "FAIL: %s\n" f);
    Printf.eprintf "%d/%d thumbnail web tests failed\n" (List.length !failures)
      !tests_run;
    exit 1
  end
