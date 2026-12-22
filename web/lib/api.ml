open Discstore
open Accounts
open Web_response

type t = {
  config : Config.t;
  backend : Backend.t;
  local_store : Store.Local.t option;
  upload_dir : string;
  upload_lock : Eio.Mutex.t;
}

type reply = Web_response.reply

let rec mkdir_p path =
  if path = "" || path = "." || path = "/" then ()
  else if Sys.file_exists path then ()
  else begin
    mkdir_p (Filename.dirname path);
    try Sys.mkdir path 0o700 with Sys_error _ -> ()
  end

let create ?sw ?net ?clock (config : Config.t) =
  let upload_dir = Filename.concat config.data_dir "uploads" in
  mkdir_p upload_dir;
  let backend, local_store =
    if config.Config.backend = "local" then
      let local = Store.Local.create config in
      (Backend.of_local_store local, Some local)
    else (Discstore_discord.Backend_factory.create ?sw ?net ?clock config, None)
  in
  try
    Accounts.bootstrap_admin (Backend.catalog backend) config;
    {
      config;
      backend;
      local_store;
      upload_dir;
      upload_lock = Eio.Mutex.create ();
    }
  with exn ->
    Backend.close backend;
    raise exn

let close t = Backend.close t.backend
let catalog t = Backend.catalog t.backend
let backend t = t.backend

let store t =
  match t.local_store with
  | Some store -> store
  | None -> raise (Failure "store is not available with an external backend")

let json_reply ?(status = `OK) ?(headers = []) json =
  {
    status;
    headers = ("Content-Type", "application/json") :: headers;
    body = Yojson.Basic.to_string json;
    stream = None;
  }

let error_reply ?(status = `Bad_request) ?(headers = []) message =
  json_reply ~status ~headers (`Assoc [ ("error", `String message) ])

let empty_reply ?(status = `No_content) ?(headers = []) () =
  { status; headers; body = ""; stream = None }

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with ~suffix s =
  let l = String.length s and sl = String.length suffix in
  l >= sl && String.sub s (l - sl) sl = suffix

let strip_quotes s =
  let len = String.length s in
  if
    len >= 2
    && ((s.[0] = '"' && s.[len - 1] = '"')
       || (s.[0] = '\'' && s.[len - 1] = '\''))
  then String.sub s 1 (len - 2)
  else s

let hex_value c =
  if c >= '0' && c <= '9' then Some (Char.code c - Char.code '0')
  else if c >= 'a' && c <= 'f' then Some (Char.code c - Char.code 'a' + 10)
  else if c >= 'A' && c <= 'F' then Some (Char.code c - Char.code 'A' + 10)
  else None

let url_decode ?(plus = false) s =
  let out = Buffer.create (String.length s) in
  let len = String.length s in
  let rec loop i =
    if i >= len then ()
    else
      match s.[i] with
      | '+' when plus ->
          Buffer.add_char out ' ';
          loop (i + 1)
      | '%' when i + 2 < len -> (
          match (hex_value s.[i + 1], hex_value s.[i + 2]) with
          | Some hi, Some lo ->
              Buffer.add_char out (Char.chr ((hi lsl 4) lor lo));
              loop (i + 3)
          | _ ->
              Buffer.add_char out s.[i];
              loop (i + 1))
      | c ->
          Buffer.add_char out c;
          loop (i + 1)
  in
  loop 0;
  Buffer.contents out

let path_of_resource resource =
  match String.index_opt resource '?' with
  | Some i -> String.sub resource 0 i
  | None -> resource

let parse_resource request =
  let resource = Http.Request.resource request in
  let path, query =
    match String.index_opt resource '?' with
    | Some i ->
        ( String.sub resource 0 i,
          String.sub resource (i + 1) (String.length resource - i - 1) )
    | None -> (resource, "")
  in
  let segments =
    String.split_on_char '/' path
    |> List.filter (fun s -> s <> "")
    |> List.map (url_decode ~plus:false)
  in
  let params =
    if query = "" then []
    else
      String.split_on_char '&' query
      |> List.filter (fun s -> s <> "")
      |> List.map (fun pair ->
          match String.index_opt pair '=' with
          | Some i ->
              ( url_decode ~plus:true (String.sub pair 0 i),
                url_decode ~plus:true
                  (String.sub pair (i + 1) (String.length pair - i - 1)) )
          | None -> (url_decode ~plus:true pair, ""))
  in
  (path, segments, params)

let param params name = List.assoc_opt name params

let int_param params name default =
  match param params name with
  | None -> Ok default
  | Some value -> (
      match int_of_string_opt value with
      | Some n -> Ok n
      | None -> Error (Printf.sprintf "invalid integer for %s" name))

let user_json (user : Catalog.user) =
  `Assoc
    [
      ("id", `String user.id);
      ("username", `String user.username);
      ("role", `String user.role);
      ("created_at", `Float user.created_at);
    ]

let object_fields (obj : Catalog.object_info) =
  [
    ("id", `String obj.id);
    ("owner", `String obj.owner);
    ("name", `String obj.name);
    ("size", `Int obj.size);
    ("whole_hash", `String obj.whole_hash);
    ("codec_summary", `String obj.codec_summary);
    ( "preview_ref",
      match obj.preview_ref with None -> `Null | Some ref -> `String ref );
    ("state", `String obj.state);
    ("created_at", `Float obj.created_at);
  ]

let object_json obj = `Assoc (object_fields obj)

let chunk_json (chunk : Catalog.chunk) =
  `Assoc
    [
      ("id", `String chunk.id);
      ("plaintext_size", `Int chunk.plaintext_size);
      ("stored_size", `Int chunk.stored_size);
      ("codec", `String (Codec.to_string chunk.codec));
      ("flags", `Int chunk.flags);
      ("container_version", `Int chunk.container_version);
    ]

let api_key_json (key : Catalog.api_key) =
  `Assoc
    [
      ("id", `String key.id);
      ("label", `String key.label);
      ("user_id", `String key.user_id);
      ("revoked", `Bool key.revoked);
      ("created_at", `Float key.created_at);
      ( "revoked_at",
        match key.revoked_at with None -> `Null | Some t -> `Float t );
    ]

let upload_session_json (session : Catalog.upload_session) =
  `Assoc
    [
      ("id", `String session.id);
      ("owner", `String session.owner);
      ("name", `String session.name);
      ("acknowledged_offset", `Int session.acknowledged_offset);
      ("chunk_plan", `String session.chunk_plan);
      ("expires_at", `Float session.expires_at);
      ("created_at", `Float session.created_at);
    ]

let json_member_string json name =
  match Yojson.Basic.Util.member name json with
  | `String s -> Some s
  | _ -> None

let json_member_opt_string json name =
  match Yojson.Basic.Util.member name json with
  | `Null -> Some None
  | `String s -> Some (Some s)
  | _ -> None

let json_body_max_bytes = 64 * 1024
let multipart_overhead_bytes = 64 * 1024
let body_too_large = "request body too large"

let max_object_bytes t =
  let volumes = Catalog.list_volumes (catalog t) in
  List.fold_left
    (fun acc (volume : Catalog.volume) -> max acc volume.max_file_bytes)
    t.config.default_max_file_bytes volumes

let upload_body_max_bytes t = max_object_bytes t + multipart_overhead_bytes

let read_body ?(max_bytes = json_body_max_bytes) request body =
  try
    match Http.Request.content_length request with
    | Some expected when expected > max_bytes -> Error body_too_large
    | _ -> (
        let reader = Eio.Buf_read.of_flow ~max_size:(max_bytes + 1) body in
        let data = Eio.Buf_read.take_all reader in
        if String.length data > max_bytes then Error body_too_large
        else
          match Http.Request.content_length request with
          | Some expected when expected <> String.length data ->
              Error "incomplete request body"
          | _ -> Ok data)
  with
  | Eio.Buf_read.Buffer_limit_exceeded -> Error body_too_large
  | exn ->
      Log.error "request_body_read_failed"
        [ ("error", `String (Printexc.to_string exn)) ];
      Error "failed to read request body"

let parse_json data =
  try Ok (Yojson.Basic.from_string data)
  with Yojson.Json_error message -> Error ("invalid JSON: " ^ message)

let read_json request body =
  match read_body request body with
  | Error message -> Error message
  | Ok data -> parse_json data

let find_substring s sub start =
  let n = String.length s and m = String.length sub in
  let rec at i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else at (i + 1)
  in
  at start

let split_substring ~sep s =
  let sep_len = String.length sep in
  let rec loop start acc =
    match find_substring s sep start with
    | None -> List.rev (String.sub s start (String.length s - start) :: acc)
    | Some i -> loop (i + sep_len) (String.sub s start (i - start) :: acc)
  in
  if sep = "" then [ s ] else loop 0 []

let find_boundary content_type =
  String.split_on_char ';' content_type
  |> List.find_map (fun part ->
      let part = String.trim part in
      let lower = String.lowercase_ascii part in
      if starts_with ~prefix:"boundary=" lower then
        let value = String.sub part 9 (String.length part - 9) in
        Some (strip_quotes (String.trim value))
      else None)

let parse_disposition value =
  let parts = String.split_on_char ';' value in
  let param name =
    List.find_map
      (fun part ->
        let part = String.trim part in
        match String.index_opt part '=' with
        | Some i
          when String.lowercase_ascii (String.trim (String.sub part 0 i)) = name
          ->
            Some
              (strip_quotes
                 (String.trim
                    (String.sub part (i + 1) (String.length part - i - 1))))
        | _ -> None)
      (match parts with [] -> [] | _ :: rest -> rest)
  in
  (param "name", param "filename")

let parse_multipart content_type body =
  match find_boundary content_type with
  | None -> Error "multipart boundary missing"
  | Some boundary -> (
      let delimiter = "--" ^ boundary in
      let parts = split_substring ~sep:delimiter body in
      let parsed =
        List.filter_map
          (fun raw ->
            let raw =
              if starts_with ~prefix:"\r\n" raw then
                String.sub raw 2 (String.length raw - 2)
              else raw
            in
            if raw = "" || starts_with ~prefix:"--" raw then None
            else
              let part =
                if ends_with ~suffix:"\r\n" raw then
                  String.sub raw 0 (String.length raw - 2)
                else raw
              in
              match find_substring part "\r\n\r\n" 0 with
              | None -> None
              | Some i ->
                  let headers = String.sub part 0 i in
                  let content =
                    String.sub part (i + 4) (String.length part - i - 4)
                  in
                  let disposition =
                    String.split_on_char '\n' headers
                    |> List.find_map (fun line ->
                        let line =
                          let line =
                            if ends_with ~suffix:"\r" line then
                              String.sub line 0 (String.length line - 1)
                            else line
                          in
                          String.trim line
                        in
                        let lower = String.lowercase_ascii line in
                        if starts_with ~prefix:"content-disposition:" lower then
                          Some
                            (String.trim
                               (String.sub line 20 (String.length line - 20)))
                        else None)
                  in
                  Option.map
                    (fun disposition ->
                      let name, filename = parse_disposition disposition in
                      (name, filename, content))
                    disposition)
          parts
      in
      let file_part =
        match
          List.find_opt
            (fun (name, filename, _) -> filename <> None || name = Some "file")
            parsed
        with
        | Some part -> Some part
        | None -> ( match parsed with p :: _ -> Some p | [] -> None)
      in
      match file_part with
      | None -> Error "multipart file part missing"
      | Some (part_name, filename, content) ->
          let name =
            match
              List.find_opt
                (fun (name, filename, _) ->
                  name = Some "name" && filename = None)
                parsed
            with
            | Some (_, _, value) when String.trim value <> "" ->
                Some (String.trim value)
            | _ -> (
                match filename with
                | Some filename when filename <> "" -> Some filename
                | _ -> (
                    match part_name with
                    | Some name when name <> "" && name <> "file" -> Some name
                    | _ -> None))
          in
          Ok (name, content))

let require_auth t headers =
  match Accounts.authenticate (catalog t) headers with
  | Some principal -> Ok principal
  | None -> Error (error_reply ~status:`Unauthorized "authentication required")

let require_admin t headers =
  match require_auth t headers with
  | Error err -> Error err
  | Ok principal when principal.user.role = "admin" -> Ok principal
  | Ok _ -> Error (error_reply ~status:`Forbidden "admin required")

let can_access principal (obj : Catalog.object_info) =
  principal.user.role = "admin" || obj.owner = principal.user.id

let upload_path t id = Filename.concat t.upload_dir (id ^ ".part")

let remove_upload_file t id =
  let path = upload_path t id in
  if Sys.file_exists path then try Sys.remove path with Sys_error _ -> ()

let write_at path offset data =
  let oc = open_out_gen [ Open_wronly; Open_creat; Open_binary ] 0o600 path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      seek_out oc offset;
      output_string oc data;
      flush oc)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let upload_error message =
  if message = body_too_large then
    error_reply ~status:`Request_entity_too_large
      ~headers:[ ("Connection", "close") ]
      message
  else error_reply ~status:`Bad_request message

let internal_error message =
  Log.error "internal_error" [ ("error", `String message) ];
  error_reply ~status:`Internal_server_error "internal server error"

let store_error_reply exn =
  let message =
    match exn with
    | Store.Error msg | Catalog.Error msg -> msg
    | _ -> Printexc.to_string exn
  in
  if
    String.length message >= 17
    && String.sub (String.lowercase_ascii message) 0 17 = "object exceeds ma"
  then
    error_reply ~status:`Request_entity_too_large "object exceeds maximum size"
  else internal_error message

let upload_object t principal request body =
  let headers = Http.Request.headers request in
  let content_type =
    Option.value ~default:"" (Http.Header.get headers "content-type")
  in
  let query_params = request |> parse_resource |> fun (_, _, p) -> p in
  let max_body = upload_body_max_bytes t in
  let parsed =
    if
      starts_with ~prefix:"multipart/form-data"
        (String.lowercase_ascii (String.trim content_type))
    then
      match read_body ~max_bytes:max_body request body with
      | Error message -> Error message
      | Ok data -> parse_multipart content_type data
    else
      match read_body ~max_bytes:max_body request body with
      | Error message -> Error message
      | Ok data -> (
          let name =
            match param query_params "name" with
            | Some name when name <> "" -> Some name
            | _ -> (
                match Http.Header.get headers "x-object-name" with
                | Some name when name <> "" -> Some name
                | _ -> (
                    match Http.Header.get headers "content-disposition" with
                    | Some value -> (
                        match parse_disposition value with
                        | _, Some filename when filename <> "" -> Some filename
                        | _ -> None)
                    | None -> None))
          in
          match name with
          | Some name -> Ok (Some name, data)
          | None -> Error "object name is required")
  in
  match parsed with
  | Error message -> upload_error message
  | Ok (None, _) -> upload_error "object name is required"
  | Ok (Some name, data) -> (
      try
        let obj = Backend.put t.backend ~name data in
        ignore
          (Catalog.set_object_owner (catalog t) ~id:obj.id
             ~owner:principal.Accounts.user.id);
        let obj = { obj with owner = principal.Accounts.user.id } in
        json_reply ~status:`Created (object_json obj)
      with exn -> store_error_reply exn)

let list_objects t principal params =
  let limit =
    match int_param params "limit" 50 with
    | Ok n -> max 1 (min 1000 n)
    | Error message -> raise (Failure message)
  in
  let offset =
    match int_param params "offset" 0 with
    | Ok n -> max 0 n
    | Error message -> raise (Failure message)
  in
  let owner =
    if principal.Accounts.user.role = "admin" then
      match param params "owner" with
      | Some owner when owner <> "" -> Some owner
      | _ -> None
    else Some principal.Accounts.user.id
  in
  let objects =
    Catalog.list_objects_page (catalog t) ?owner ~limit ~offset ()
  in
  let total = Catalog.count_objects (catalog t) ?owner () in
  json_reply
    (`Assoc
       [
         ("objects", `List (List.map object_json objects));
         ("limit", `Int limit);
         ("offset", `Int offset);
         ("total", `Int total);
       ])

let get_object_metadata t principal id =
  match Catalog.get_object (catalog t) id with
  | None -> error_reply ~status:`Not_found "object not found"
  | Some obj when not (can_access principal obj) ->
      error_reply ~status:`Forbidden "forbidden"
  | Some obj -> (
      try
        let _obj, chunks = Backend.stat t.backend id in
        let fields =
          object_fields obj @ [ ("chunks", `List (List.map chunk_json chunks)) ]
        in
        json_reply (`Assoc fields)
      with exn -> store_error_reply exn)

let download_object t principal request id =
  Content.download t.backend principal request id

let thumbnail_object t principal request id =
  match Catalog.get_object (catalog t) id with
  | None -> error_reply ~status:`Not_found "object not found"
  | Some obj when not (can_access principal obj) ->
      error_reply ~status:`Forbidden "forbidden"
  | Some _ -> (
      match Backend.get_preview t.backend id with
      | None -> error_reply ~status:`Not_found "preview not found"
      | Some data ->
          let is_head = Http.Request.meth request = `HEAD in
          {
            status = `OK;
            headers =
              [
                ("Content-Type", "image/webp");
                ("Content-Length", string_of_int (String.length data));
                ("X-Content-Type-Options", "nosniff");
              ];
            body = (if is_head then "" else data);
            stream = None;
          })

let delete_object t principal id =
  match Catalog.get_object (catalog t) id with
  | None -> error_reply ~status:`Not_found "object not found"
  | Some obj when not (can_access principal obj) ->
      error_reply ~status:`Forbidden "forbidden"
  | Some _ -> (
      try
        Backend.remove t.backend id;
        empty_reply ()
      with
      | Store.Error msg when starts_with ~prefix:"object not found" msg ->
          error_reply ~status:`Not_found "object not found"
      | exn -> store_error_reply exn)

let load_upload_session t principal id =
  match Catalog.get_upload_session (catalog t) id with
  | None -> Error (error_reply ~status:`Not_found "upload session not found")
  | Some session when session.expires_at <= Catalog.now () ->
      Catalog.delete_upload_session (catalog t) id;
      remove_upload_file t id;
      Error (error_reply ~status:`Not_found "upload session not found")
  | Some session
    when principal.Accounts.user.role <> "admin"
         && session.owner <> principal.Accounts.user.id ->
      Error (error_reply ~status:`Forbidden "forbidden")
  | Some session -> Ok session

let create_upload_session t principal request body =
  match read_json request body with
  | Error message -> upload_error message
  | Ok json -> (
      match json_member_string json "name" with
      | None -> upload_error "name is required"
      | Some name when String.trim name = "" -> upload_error "name is required"
      | Some name ->
          let now = Catalog.now () in
          let id = "ups-" ^ Crypto.random_id () in
          let session : Catalog.upload_session =
            {
              id;
              object_id = None;
              owner = principal.Accounts.user.id;
              name;
              acknowledged_offset = 0;
              chunk_plan = "[]";
              expires_at = now +. t.config.session_ttl_seconds;
              created_at = now;
            }
          in
          Catalog.insert_upload_session (catalog t) session;
          (try write_at (upload_path t id) 0 "" with _ -> ());
          json_reply ~status:`Created (upload_session_json session))

let get_upload_session_status t principal id =
  match load_upload_session t principal id with
  | Error reply -> reply
  | Ok session -> json_reply (upload_session_json session)

let upload_offset request params =
  match param params "offset" with
  | Some value -> (
      match int_of_string_opt value with
      | Some n when n >= 0 -> Ok n
      | _ -> Error "invalid offset")
  | None -> (
      let headers = Http.Request.headers request in
      match Http.Header.get headers "content-range" with
      | Some value ->
          let value = String.trim value in
          if starts_with ~prefix:"bytes " (String.lowercase_ascii value) then
            let range =
              String.sub value 6 (String.length value - 6) |> String.trim
            in
            let start =
              match String.index_opt range '-' with
              | Some i -> String.sub range 0 i |> String.trim
              | None -> range
            in
            match int_of_string_opt start with
            | Some n when n >= 0 -> Ok n
            | _ -> Error "invalid offset"
          else Error "invalid offset"
      | None -> (
          match Http.Header.get headers "x-upload-offset" with
          | Some value -> (
              match int_of_string_opt (String.trim value) with
              | Some n when n >= 0 -> Ok n
              | _ -> Error "invalid offset")
          | None -> Error "offset is required"))

let put_upload_session t principal request body id =
  let _path, _segments, params = parse_resource request in
  match load_upload_session t principal id with
  | Error reply -> reply
  | Ok _ -> (
      match upload_offset request params with
      | Error message -> upload_error message
      | Ok offset -> (
          match read_body ~max_bytes:(upload_body_max_bytes t) request body with
          | Error message -> upload_error message
          | Ok data ->
              Eio.Mutex.use_ro t.upload_lock (fun () ->
                  match load_upload_session t principal id with
                  | Error reply -> reply
                  | Ok session -> (
                      let ack = session.acknowledged_offset in
                      if offset <> ack then
                        json_reply ~status:`Conflict
                          (`Assoc
                             [
                               ( "error",
                                 `String
                                   "offset does not match acknowledged offset"
                               );
                               ("acknowledged_offset", `Int ack);
                             ])
                      else
                        let new_offset = offset + String.length data in
                        if new_offset > max_object_bytes t then
                          error_reply ~status:`Request_entity_too_large
                            "object exceeds maximum size"
                        else
                          try
                            write_at (upload_path t session.id) offset data;
                            Catalog.update_upload_session_offset (catalog t)
                              ~id:session.id ~acknowledged_offset:new_offset;
                            json_reply
                              (`Assoc
                                 [
                                   ("id", `String session.id);
                                   ("name", `String session.name);
                                   ("acknowledged_offset", `Int new_offset);
                                   ("expires_at", `Float session.expires_at);
                                 ])
                          with exn -> store_error_reply exn))))

let complete_upload_session t principal id =
  Eio.Mutex.use_ro t.upload_lock (fun () ->
      match load_upload_session t principal id with
      | Error reply -> reply
      | Ok session -> (
          try
            let path = upload_path t session.id in
            let data = if Sys.file_exists path then read_file path else "" in
            let obj = Backend.put t.backend ~name:session.name data in
            ignore
              (Catalog.set_object_owner (catalog t) ~id:obj.id
                 ~owner:session.owner);
            let obj = { obj with owner = session.owner } in
            remove_upload_file t session.id;
            Catalog.delete_upload_session (catalog t) session.id;
            json_reply ~status:`Created (object_json obj)
          with exn -> store_error_reply exn))

let delete_upload_session t principal id =
  Eio.Mutex.use_ro t.upload_lock (fun () ->
      match load_upload_session t principal id with
      | Error reply -> reply
      | Ok session ->
          remove_upload_file t session.id;
          Catalog.delete_upload_session (catalog t) session.id;
          empty_reply ())

let login t request body =
  match read_json request body with
  | Error message -> upload_error message
  | Ok json -> (
      match
        (json_member_string json "username", json_member_string json "password")
      with
      | Some username, Some password -> (
          match
            Accounts.login (catalog t) ~config:t.config ~username ~password
          with
          | None ->
              error_reply ~status:`Unauthorized "invalid username or password"
          | Some (token, session, user) ->
              let max_age = max 0 (int_of_float t.config.session_ttl_seconds) in
              let cookie =
                Accounts.create_session_cookie ~config:t.config ~max_age token
              in
              json_reply ~status:`OK
                ~headers:[ ("Set-Cookie", cookie) ]
                (`Assoc
                   [
                     ("token", `String token);
                     ("user", user_json user);
                     ("expires_at", `Float session.expires_at);
                   ]))
      | _ -> upload_error "username and password are required")

let logout t request =
  Accounts.logout (catalog t) (Http.Request.headers request);
  let cookie = Accounts.clear_session_cookie ~config:t.config in
  empty_reply ~headers:[ ("Set-Cookie", cookie) ] ()

let admin_list_users t _principal =
  let users = Catalog.list_users (catalog t) in
  json_reply (`Assoc [ ("users", `List (List.map user_json users)) ])

let admin_create_user t request body =
  match read_json request body with
  | Error message -> upload_error message
  | Ok json -> (
      let username_opt = json_member_string json "username" in
      let password_opt = json_member_string json "password" in
      let role_opt = json_member_opt_string json "role" in
      match (username_opt, password_opt, role_opt) with
      | Some username, Some password, Some role_opt
        when String.trim username <> "" && password <> "" -> (
          let username = String.trim username in
          let role = Option.value ~default:"user" role_opt in
          if role <> "admin" && role <> "user" then
            upload_error "role must be admin or user"
          else if Catalog.get_user_by_username (catalog t) username <> None then
            error_reply ~status:`Conflict "username already exists"
          else
            try
              let user =
                Accounts.create_user (catalog t) ~username ~password ~role
              in
              json_reply ~status:`Created (user_json user)
            with exn -> store_error_reply exn)
      | _ -> upload_error "username, password and role are required")

let admin_delete_user t _principal id =
  match Catalog.get_user (catalog t) id with
  | None -> error_reply ~status:`Not_found "user not found"
  | Some _ ->
      ignore (Catalog.delete_user (catalog t) id);
      empty_reply ()

let admin_list_keys t _principal =
  let keys = Catalog.list_api_keys (catalog t) in
  json_reply (`Assoc [ ("keys", `List (List.map api_key_json keys)) ])

let admin_create_key t request body =
  match read_json request body with
  | Error message -> upload_error message
  | Ok json -> (
      match json_member_string json "user_id" with
      | None -> upload_error "user_id is required"
      | Some user_id -> (
          match Catalog.get_user (catalog t) user_id with
          | None -> error_reply ~status:`Not_found "user not found"
          | Some _ -> (
              let label =
                match json_member_string json "label" with
                | Some label -> label
                | None -> ""
              in
              try
                let raw, key =
                  Accounts.create_api_key (catalog t) ~user_id ~label
                in
                let fields =
                  match api_key_json key with
                  | `Assoc fields -> ("key", `String raw) :: fields
                  | _ -> assert false
                in
                json_reply ~status:`Created (`Assoc fields)
              with exn -> store_error_reply exn)))

let admin_revoke_key t _principal id =
  match Catalog.get_api_key (catalog t) id with
  | None -> error_reply ~status:`Not_found "api key not found"
  | Some _ -> (
      ignore (Accounts.revoke_api_key (catalog t) id);
      match Catalog.get_api_key (catalog t) id with
      | Some key -> json_reply (api_key_json key)
      | None -> error_reply ~status:`Not_found "api key not found")

let admin_usage t _principal =
  let volumes = Catalog.list_volumes (catalog t) in
  let guild_totals = Hashtbl.create 8 in
  List.iter
    (fun (volume : Catalog.volume) ->
      let current =
        match Hashtbl.find_opt guild_totals volume.guild_id with
        | Some n -> n
        | None -> 0
      in
      Hashtbl.replace guild_totals volume.guild_id (current + volume.used_bytes))
    volumes;
  let guilds =
    Hashtbl.to_seq guild_totals
    |> List.of_seq
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
    |> List.map (fun (guild_id, used) ->
        `Assoc [ ("guild_id", `String guild_id); ("used_bytes", `Int used) ])
  in
  let total =
    List.fold_left
      (fun acc (v : Catalog.volume) -> acc + v.used_bytes)
      0 volumes
  in
  let volume_json (v : Catalog.volume) =
    `Assoc
      [
        ("id", `String v.id);
        ("guild_id", `String v.guild_id);
        ("channel_id", `String v.channel_id);
        ("used_bytes", `Int v.used_bytes);
        ("max_file_bytes", `Int v.max_file_bytes);
        ("health", `String v.health);
      ]
  in
  json_reply
    (`Assoc
       [
         ("volumes", `List (List.map volume_json volumes));
         ("guilds", `List guilds);
         ("total_used_bytes", `Int total);
       ])

let metrics_samples t =
  let stats = Catalog.stats (catalog t) in
  let usage = Usage.compute (catalog t) in
  let gauge ?labels name help value =
    Metrics.sample ?labels ~help Metrics.Gauge name (float_of_int value)
  in
  [
    gauge "discstore_objects" "Objects in the catalog" stats.stat_objects;
    gauge "discstore_chunks" "Chunks in the catalog" stats.stat_chunks;
    gauge "discstore_locations" "Chunk locations in the catalog"
      stats.stat_locations;
    gauge "discstore_object_bytes" "Logical bytes of all objects"
      stats.stat_object_bytes;
    gauge "discstore_stored_bytes" "Stored (compressed, encrypted) chunk bytes"
      stats.stat_stored_bytes;
    gauge "discstore_used_bytes_total"
      "Bytes stored across all volumes, replicas included"
      usage.total_used_bytes;
    gauge "discstore_volumes_unhealthy" "Volumes not marked healthy"
      usage.unhealthy;
  ]
  @ List.concat_map
      (fun (volume : Catalog.volume) ->
        let labels = [ ("volume", volume.id); ("guild", volume.guild_id) ] in
        [
          gauge ~labels "discstore_volume_used_bytes" "Bytes stored per volume"
            volume.used_bytes;
          gauge ~labels "discstore_volume_healthy"
            "1 when the volume is healthy, 0 otherwise"
            (if volume.health = "healthy" then 1 else 0);
        ])
      usage.volumes
  @ List.map
      (fun (guild, used) ->
        gauge
          ~labels:[ ("guild", guild) ]
          "discstore_guild_used_bytes" "Bytes stored per guild" used)
      usage.guilds

let metrics t _principal =
  {
    status = `OK;
    headers = [ ("Content-Type", "text/plain; version=0.0.4; charset=utf-8") ];
    body = Metrics.render (metrics_samples t);
    stream = None;
  }

let dispatch t request body =
  let _path, segments, params = parse_resource request in
  let meth = Http.Request.meth request in
  let headers = Http.Request.headers request in
  match (meth, segments) with
  | `GET, [ "status" ] -> json_reply (`Assoc [ ("status", `String "ok") ])
  | `GET, [ "metrics" ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok principal -> metrics t principal)
  | `POST, [ "login" ] ->
      let content_type =
        Option.value ~default:"" (Http.Header.get headers "content-type")
      in
      if
        starts_with ~prefix:"application/x-www-form-urlencoded"
          (String.lowercase_ascii (String.trim content_type))
      then Ui.login_form ~config:t.config ~backend:t.backend request body
      else login t request body
  | `POST, [ "logout" ] ->
      let content_type =
        Option.value ~default:"" (Http.Header.get headers "content-type")
      in
      if
        starts_with ~prefix:"application/x-www-form-urlencoded"
          (String.lowercase_ascii (String.trim content_type))
      then Ui.logout_form ~config:t.config ~backend:t.backend request
      else logout t request
  | `POST, [ "objects" ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> upload_object t principal request body)
  | `PUT, [ "objects" ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> upload_object t principal request body)
  | `GET, [ "objects" ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> (
          try list_objects t principal params
          with Failure message -> upload_error message))
  | `GET, [ "objects"; id ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> get_object_metadata t principal id)
  | `DELETE, [ "objects"; id ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> delete_object t principal id)
  | (`GET | `HEAD), [ "objects"; id; "content" ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> download_object t principal request id)
  | (`GET | `HEAD), [ "objects"; id; "thumb" ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> thumbnail_object t principal request id)
  | `POST, [ "upload-sessions" ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> create_upload_session t principal request body)
  | `GET, [ "upload-sessions"; id ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> get_upload_session_status t principal id)
  | `PUT, [ "upload-sessions"; id ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> put_upload_session t principal request body id)
  | `PATCH, [ "upload-sessions"; id ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> put_upload_session t principal request body id)
  | `POST, [ "upload-sessions"; id; "complete" ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> complete_upload_session t principal id)
  | `DELETE, [ "upload-sessions"; id ] -> (
      match require_auth t headers with
      | Error reply -> reply
      | Ok principal -> delete_upload_session t principal id)
  | `GET, [ "admin"; "users" ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok principal -> admin_list_users t principal)
  | `POST, [ "admin"; "users" ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok _principal -> admin_create_user t request body)
  | `DELETE, [ "admin"; "users"; id ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok principal -> admin_delete_user t principal id)
  | `GET, [ "admin"; "keys" ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok principal -> admin_list_keys t principal)
  | `POST, [ "admin"; "keys" ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok _principal -> admin_create_key t request body)
  | `POST, [ "admin"; "keys"; id; "revoke" ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok principal -> admin_revoke_key t principal id)
  | `GET, [ "admin"; "usage" ] -> (
      match require_admin t headers with
      | Error reply -> reply
      | Ok principal -> admin_usage t principal)
  | `GET, ([] | [ _ ]) ->
      Ui.handle ~config:t.config ~backend:t.backend request body
  | (`GET | `HEAD), [ _; "content" ] ->
      Ui.handle ~config:t.config ~backend:t.backend request body
  | `POST, ([ "upload" ] | [ _; "delete" ]) ->
      Ui.handle ~config:t.config ~backend:t.backend request body
  | _ -> error_reply ~status:`Not_found "not found"

let handle t request body =
  try dispatch t request body with
  | Store.Error msg | Catalog.Error msg | Config.Error msg -> internal_error msg
  | exn -> internal_error (Printexc.to_string exn)

(* Only method, path (no query string), status and duration are logged. *)
let log_request ~meth ~path ~status ~elapsed_ms =
  Metrics.incr
    ~labels:[ ("status", string_of_int status) ]
    ~help:"HTTP requests by status" "discstore_http_requests_total";
  Log.info "http_request"
    [
      ("method", `String (Http.Method.to_string meth));
      ("path", `String path);
      ("status", `Int status);
      ("duration_ms", `Float (Float.round (elapsed_ms *. 10.0) /. 10.0));
    ]

let make_server t =
  let callback _conn request body =
    let started = Unix.gettimeofday () in
    let reply = handle t request body in
    let path = path_of_resource (Http.Request.resource request) in
    let elapsed_ms = (Unix.gettimeofday () -. started) *. 1000.0 in
    log_request
      ~meth:(Http.Request.meth request)
      ~path
      ~status:(Http.Status.to_int reply.status)
      ~elapsed_ms;
    match reply.stream with
    | Some source ->
        Cohttp_eio.Server.respond ~status:reply.status
          ~headers:(Http.Header.of_list reply.headers)
          ~body:source ()
    | None ->
        Cohttp_eio.Server.respond_string ~status:reply.status
          ~headers:(Http.Header.of_list reply.headers)
          ~body:reply.body ()
  in
  Cohttp_eio.Server.make ~callback ()

let parse_listen_address address =
  match address with
  | "localhost" -> (Eio.Net.Ipaddr.V4.loopback :> Eio.Net.Ipaddr.v4v6)
  | _ ->
      let unix_addr = Unix.inet_addr_of_string address in
      Eio_unix.Net.Ipaddr.of_unix unix_addr

let run ?stop ?(on_error = fun _ -> ()) ~sw ~net t =
  let addr =
    `Tcp (parse_listen_address t.config.listen_address, t.config.listen_port)
  in
  let socket = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:128 net addr in
  Cohttp_eio.Server.run ?stop ~on_error socket (make_server t);
  ()
