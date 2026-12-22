open Discstore
open Accounts

let stylesheet =
  "body { background: #fff; color: #000; font-family: Georgia, \"Times New \
   Roman\", serif; margin: 1em; line-height: 1.4; }\n\
   h1 { font-size: 1.6em; }\n\
   table { border-collapse: collapse; }\n\
   th, td { text-align: left; padding: 0.2em 1em 0.2em 0; border-bottom: 1px \
   solid #ccc; }\n\
   pre { white-space: pre-wrap; word-wrap: break-word; }\n\
   img.thumb { max-width: 48px; max-height: 48px; vertical-align: middle; }\n\
   form.inline { display: inline; }\n"

let reply ?(status = `OK) ?(headers = []) ~content_type body :
    Web_response.reply =
  {
    status;
    headers = ("Content-Type", content_type) :: headers;
    body;
    stream = None;
  }

let html_reply ?status ?headers body =
  reply ?status ?headers ~content_type:"text/html; charset=utf-8" body

let redirect ?(cookie = None) location : Web_response.reply =
  let headers =
    ("Location", location)
    ::
    (match cookie with
    | None -> []
    | Some value -> [ ("Set-Cookie", value) ])
  in
  { status = `See_other; headers; body = ""; stream = None }

let escape_html s =
  let buffer = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '&' -> Buffer.add_string buffer "&amp;"
      | '<' -> Buffer.add_string buffer "&lt;"
      | '>' -> Buffer.add_string buffer "&gt;"
      | '"' -> Buffer.add_string buffer "&quot;"
      | '\'' -> Buffer.add_string buffer "&#39;"
      | c -> Buffer.add_char buffer c)
    s;
  Buffer.contents buffer

let url_encode s =
  let buffer = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      let unreserved =
        (code >= Char.code 'a' && code <= Char.code 'z')
        || (code >= Char.code 'A' && code <= Char.code 'Z')
        || (code >= Char.code '0' && code <= Char.code '9')
        || c = '-' || c = '_' || c = '.' || c = '~'
      in
      if unreserved then Buffer.add_char buffer c
      else Buffer.add_string buffer (Printf.sprintf "%%%02X" code))
    s;
  Buffer.contents buffer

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

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with ~suffix s =
  let l = String.length s and sl = String.length suffix in
  l >= sl && String.sub s (l - sl) sl = suffix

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

let strip_quotes s =
  let len = String.length s in
  if
    len >= 2
    && ((s.[0] = '"' && s.[len - 1] = '"')
       || (s.[0] = '\'' && s.[len - 1] = '\''))
  then String.sub s 1 (len - 2)
  else s

let form_value data name =
  String.split_on_char '&' data
  |> List.find_map (fun pair ->
      match String.index_opt pair '=' with
      | Some i when String.sub pair 0 i = name ->
          Some
            (url_decode ~plus:true
               (String.sub pair (i + 1) (String.length pair - i - 1)))
      | None when pair = name -> Some ""
      | _ -> None)

let read_body ?(max_bytes = 64 * 1024) request body =
  try
    match Http.Request.content_length request with
    | Some expected when expected > max_bytes -> Error "request body too large"
    | _ -> (
        let reader = Eio.Buf_read.of_flow ~max_size:(max_bytes + 1) body in
        let data = Eio.Buf_read.take_all reader in
        if String.length data > max_bytes then Error "request body too large"
        else
          match Http.Request.content_length request with
          | Some expected when expected <> String.length data ->
              Error "incomplete request body"
          | _ -> Ok data)
  with
  | Eio.Buf_read.Buffer_limit_exceeded -> Error "request body too large"
  | _ -> Error "failed to read request body"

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

let basename name =
  match String.rindex_opt name '/' with
  | Some i -> String.sub name (i + 1) (String.length name - i - 1)
  | None -> name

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
                        if
                          starts_with ~prefix:"content-disposition:"
                            (String.lowercase_ascii line)
                        then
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
                | Some filename when filename <> "" -> Some (basename filename)
                | _ -> (
                    match part_name with
                    | Some name when name <> "" && name <> "file" -> Some name
                    | _ -> None))
          in
          Ok (name, content))

let format_time t =
  let tm = Unix.localtime t in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min

let int_param params name default =
  match List.assoc_opt name params with
  | None -> default
  | Some value -> (
      match int_of_string_opt value with Some n -> n | None -> default)

let page ?(user : Catalog.user option) ~title body =
  let navigation =
    match user with
    | None -> ""
    | Some user ->
        Printf.sprintf
          "<p>Logged in as %s. <form class=\"inline\" method=\"post\" \
           action=\"/logout\"><button type=\"submit\">Log \
           out</button></form></p>"
          (escape_html user.username)
  in
  Printf.sprintf
    "<!DOCTYPE html>\n\
     <html>\n\
     <head>\n\
     <meta charset=\"utf-8\">\n\
     <title>%s</title>\n\
     <link rel=\"stylesheet\" href=\"/style.css\">\n\
     </head>\n\
     <body>\n\
     <h1>discstore</h1>\n\
     %s\n\
     %s\n\
     </body>\n\
     </html>\n"
    (escape_html title) navigation body

let login_page ?error () =
  let error_html =
    match error with
    | None -> ""
    | Some message ->
        Printf.sprintf "<p><strong>%s</strong></p>\n" (escape_html message)
  in
  page ~title:"Log in - discstore"
    (Printf.sprintf
       "<h2>Log in</h2>\n\
        %s<form method=\"post\" action=\"/login\">\n\
        <p><label>Username <input type=\"text\" name=\"username\" \
        autocomplete=\"username\"></label></p>\n\
        <p><label>Password <input type=\"password\" name=\"password\" \
        autocomplete=\"current-password\"></label></p>\n\
        <p><button type=\"submit\">Log in</button></p>\n\
        </form>"
       error_html)

let list_page backend (principal : principal) params =
  let limit = max 1 (min 1000 (int_param params "limit" 50)) in
  let offset = max 0 (int_param params "offset" 0) in
  let catalog = Backend.catalog backend in
  let owner =
    if principal.user.role = "admin" then None else Some principal.user.id
  in
  let objects = Catalog.list_objects_page catalog ?owner ~limit ~offset () in
  let total = Catalog.count_objects catalog ?owner () in
  let rows =
    objects
    |> List.map (fun (obj : Catalog.object_info) ->
        let preview =
          match obj.preview_ref with
          | Some _ ->
              Printf.sprintf
                "<img class=\"thumb\" src=\"/objects/%s/thumb\" alt=\"%s\"> "
                (url_encode obj.id) (escape_html obj.name)
          | None -> ""
        in
        Printf.sprintf
          "<tr><td>%s<a href=\"/%s\">%s</a></td><td>%d \
           bytes</td><td>%s</td><td>%s</td></tr>"
          preview (url_encode obj.id) (escape_html obj.name) obj.size
          (escape_html (Media.kind_label obj.name))
          (format_time obj.created_at))
    |> String.concat "\n"
  in
  let table =
    if objects = [] then "<p>No objects.</p>"
    else
      Printf.sprintf
        "<table>\n\
         <thead><tr><th>Name</th><th>Size</th><th>Type</th><th>Date</th></tr></thead>\n\
         <tbody>\n\
         %s\n\
         </tbody>\n\
         </table>"
        rows
  in
  let nav_links =
    let previous =
      if offset > 0 then
        let prev_offset = max 0 (offset - limit) in
        [
          Printf.sprintf "<a href=\"/?limit=%d&amp;offset=%d\">Previous</a>"
            limit prev_offset;
        ]
      else []
    in
    let next =
      if offset + List.length objects < total then
        [
          Printf.sprintf "<a href=\"/?limit=%d&amp;offset=%d\">Next</a>" limit
            (offset + limit);
        ]
      else []
    in
    match previous @ next with
    | [] -> ""
    | links -> Printf.sprintf "<p>%s</p>\n" (String.concat " | " links)
  in
  let count =
    if total = 0 then "0 objects"
    else
      Printf.sprintf "Showing %d-%d of %d objects" (offset + 1)
        (offset + List.length objects)
        total
  in
  let upload_form =
    "<h2>Upload</h2>\n\
     <form method=\"post\" action=\"/upload\" enctype=\"multipart/form-data\">\n\
     <p><input type=\"file\" name=\"file\"> <button \
     type=\"submit\">Upload</button></p>\n\
     </form>"
  in
  let admin_link =
    if principal.user.role = "admin" then
      "\n<p><a href=\"/admin\">Usage and volumes</a></p>"
    else ""
  in
  html_reply
    (page ~user:principal.user ~title:"Objects - discstore"
       (Printf.sprintf "<p>%s</p>\n%s\n%s\n%s%s" count table nav_links
          upload_form admin_link))

let admin_page backend (principal : principal) =
  let usage = Usage.compute (Backend.catalog backend) in
  let volume_rows =
    usage.volumes
    |> List.map (fun (volume : Catalog.volume) ->
        let health =
          if volume.health = "healthy" then "healthy"
          else Printf.sprintf "<strong>%s</strong>" (escape_html volume.health)
        in
        Printf.sprintf
          "<tr><td>%s</td><td>%s</td><td>%s</td><td>%d \
           bytes</td><td>%s</td></tr>"
          (escape_html volume.id)
          (escape_html (Usage.display_id volume.guild_id))
          (escape_html (Usage.display_id volume.channel_id))
          volume.used_bytes health)
    |> String.concat "\n"
  in
  let guild_rows =
    usage.guilds
    |> List.map (fun (guild, used) ->
        Printf.sprintf "<tr><td>%s</td><td>%d bytes</td></tr>"
          (escape_html (Usage.display_id guild))
          used)
    |> String.concat "\n"
  in
  html_reply
    (page ~user:principal.user ~title:"Admin - discstore"
       (Printf.sprintf
          "<p><a href=\"/\">Objects</a></p>\n\
           <h2>Volumes</h2>\n\
           <p>%d unhealthy</p>\n\
           <table>\n\
           <thead><tr><th>Volume</th><th>Guild</th><th>Channel</th><th>Used</th><th>Health</th></tr></thead>\n\
           <tbody>\n\
           %s\n\
           </tbody>\n\
           </table>\n\
           <h2>Guilds</h2>\n\
           <table>\n\
           <thead><tr><th>Guild</th><th>Used</th></tr></thead>\n\
           <tbody>\n\
           %s\n\
           </tbody>\n\
           </table>\n\
           <p>Total: %d bytes</p>"
          usage.unhealthy volume_rows guild_rows usage.total_used_bytes))

let object_page backend (principal : principal) id =
  let catalog = Backend.catalog backend in
  match Catalog.get_object catalog id with
  | None ->
      html_reply ~status:`Not_found
        (page ~user:principal.user ~title:"Not found - discstore"
           "<p>Object not found.</p>")
  | Some obj
    when principal.user.role <> "admin" && obj.owner <> principal.user.id ->
      html_reply ~status:`Forbidden
        (page ~user:principal.user ~title:"Forbidden - discstore"
           "<p>Forbidden.</p>")
  | Some obj ->
      let url = "/" ^ url_encode obj.id ^ "/content" in
      let inline_url = url ^ "?inline=1" in
      let viewer =
        match Media.kind_of_name obj.name with
        | Media.Image ->
            Printf.sprintf "<p><img src=\"%s\" alt=\"%s\"></p>" inline_url
              (escape_html obj.name)
        | Media.Video ->
            Printf.sprintf
              "<p><video controls src=\"%s\">Your browser cannot play this \
               video.</video></p>"
              inline_url
        | Media.Audio ->
            Printf.sprintf
              "<p><audio controls src=\"%s\">Your browser cannot play this \
               audio.</audio></p>"
              inline_url
        | Media.Text ->
            let preview_limit = 65536 in
            let preview_length = min obj.size preview_limit in
            let text =
              if preview_length = 0 then ""
              else
                try
                  Backend.read_range backend obj.id ~offset:0
                    ~length:preview_length
                with _ -> ""
            in
            let truncated =
              if obj.size > preview_length then
                Printf.sprintf "<p>Showing the first %d of %d bytes.</p>"
                  preview_length obj.size
              else ""
            in
            Printf.sprintf "<pre>%s</pre>\n%s" (escape_html text) truncated
        | Media.Other ->
            Printf.sprintf "<p>No inline preview for this file type.</p>"
      in
      let metadata =
        Printf.sprintf
          "<p><strong>Name:</strong> %s<br>\n\
           <strong>Size:</strong> %d bytes<br>\n\
           <strong>Type:</strong> %s<br>\n\
           <strong>Date:</strong> %s</p>\n\
           <p><a href=\"%s\">Download %s</a></p>"
          (escape_html obj.name) obj.size
          (escape_html (Media.kind_label obj.name))
          (format_time obj.created_at)
          url (escape_html obj.name)
      in
      let delete_form =
        Printf.sprintf
          "<h2>Delete</h2>\n\
           <form method=\"post\" action=\"/%s/delete\" onsubmit=\"return \
           confirm('Delete this object?');\">\n\
           <button type=\"submit\">Delete</button>\n\
           </form>"
          (url_encode obj.id)
      in
      html_reply
        (page ~user:principal.user
           ~title:(obj.name ^ " - discstore")
           (metadata ^ "\n" ^ viewer ^ "\n" ^ delete_form))

let max_object_bytes config backend =
  let volumes = Catalog.list_volumes (Backend.catalog backend) in
  List.fold_left
    (fun acc (volume : Catalog.volume) -> max acc volume.max_file_bytes)
    config.Config.default_max_file_bytes volumes

let login_form ~config ~backend request body =
  match read_body request body with
  | Error message ->
      html_reply ~status:`Bad_request
        (page ~title:"Log in - discstore"
           (Printf.sprintf "<p>%s</p>" (escape_html message)))
  | Ok data -> (
      let username = Option.value ~default:"" (form_value data "username") in
      let password = Option.value ~default:"" (form_value data "password") in
      match
        Accounts.login (Backend.catalog backend) ~config ~username ~password
      with
      | None ->
          html_reply ~status:`Unauthorized
            (login_page ~error:"Invalid username or password." ())
      | Some (token, _session, _user) ->
          let max_age =
            max 0 (int_of_float config.Config.session_ttl_seconds)
          in
          let cookie = Accounts.create_session_cookie ~config ~max_age token in
          redirect ~cookie:(Some cookie) "/")

let logout_form ~config ~backend request =
  Accounts.logout (Backend.catalog backend) (Http.Request.headers request);
  let cookie = Accounts.clear_session_cookie ~config in
  redirect ~cookie:(Some cookie) "/login"

let upload_form ~config ~backend (principal : principal) request body =
  let headers = Http.Request.headers request in
  let content_type =
    Option.value ~default:"" (Http.Header.get headers "content-type")
  in
  if
    not
      (starts_with ~prefix:"multipart/form-data"
         (String.lowercase_ascii (String.trim content_type)))
  then
    html_reply ~status:`Bad_request
      (page ~user:principal.user ~title:"Upload - discstore"
         "<p>Expected a multipart form upload.</p>")
  else
    let max_body = max_object_bytes config backend + (64 * 1024) in
    match read_body ~max_bytes:max_body request body with
    | Error "request body too large" ->
        html_reply ~status:`Request_entity_too_large
          (page ~user:principal.user ~title:"Upload - discstore"
             "<p>File is too large.</p>")
    | Error message ->
        html_reply ~status:`Bad_request
          (page ~user:principal.user ~title:"Upload - discstore"
             (Printf.sprintf "<p>%s</p>" (escape_html message)))
    | Ok data -> (
        match parse_multipart content_type data with
        | Error message ->
            html_reply ~status:`Bad_request
              (page ~user:principal.user ~title:"Upload - discstore"
                 (Printf.sprintf "<p>%s</p>" (escape_html message)))
        | Ok (None, _) ->
            html_reply ~status:`Bad_request
              (page ~user:principal.user ~title:"Upload - discstore"
                 "<p>No file was selected.</p>")
        | Ok (Some name, content) -> (
            if String.trim name = "" then
              html_reply ~status:`Bad_request
                (page ~user:principal.user ~title:"Upload - discstore"
                   "<p>File name is empty.</p>")
            else
              try
                let obj = Backend.put backend ~name content in
                ignore
                  (Catalog.set_object_owner (Backend.catalog backend) ~id:obj.id
                     ~owner:principal.user.id);
                redirect ("/" ^ url_encode obj.id)
              with Store.Error message ->
                let status =
                  if
                    String.length message >= 17
                    && String.lowercase_ascii (String.sub message 0 17)
                       = "object exceeds ma"
                  then `Request_entity_too_large
                  else `Internal_server_error
                in
                html_reply ~status
                  (page ~user:principal.user ~title:"Upload - discstore"
                     (Printf.sprintf "<p>Upload failed: %s</p>"
                        (escape_html message)))))

let delete_form backend (principal : principal) id =
  let catalog = Backend.catalog backend in
  match Catalog.get_object catalog id with
  | None ->
      html_reply ~status:`Not_found
        (page ~user:principal.user ~title:"Not found - discstore"
           "<p>Object not found.</p>")
  | Some obj
    when principal.user.role <> "admin" && obj.owner <> principal.user.id ->
      html_reply ~status:`Forbidden
        (page ~user:principal.user ~title:"Forbidden - discstore"
           "<p>Forbidden.</p>")
  | Some _ -> (
      try
        Backend.remove backend id;
        redirect "/"
      with Store.Error message ->
        html_reply ~status:`Internal_server_error
          (page ~user:principal.user ~title:"Delete - discstore"
             (Printf.sprintf "<p>Delete failed: %s</p>" (escape_html message))))

let handle ~config ~backend request body : Web_response.reply =
  let _path, segments, params = parse_resource request in
  let headers = Http.Request.headers request in
  let meth = Http.Request.meth request in
  let authenticate () =
    Accounts.authenticate (Backend.catalog backend) headers
  in
  let require_principal f =
    match authenticate () with
    | Some principal -> f principal
    | None -> redirect "/login"
  in
  match (meth, segments) with
  | `GET, [] -> (
      match authenticate () with
      | Some principal -> list_page backend principal params
      | None -> redirect "/login")
  | `GET, [ "login" ] -> (
      match authenticate () with
      | Some _ -> redirect "/"
      | None -> html_reply (login_page ()))
  | `GET, [ "style.css" ] ->
      reply ~content_type:"text/css; charset=utf-8" stylesheet
  | `POST, [ "login" ] -> login_form ~config ~backend request body
  | `POST, [ "logout" ] -> logout_form ~config ~backend request
  | `POST, [ "upload" ] ->
      require_principal (fun principal ->
          upload_form ~config ~backend principal request body)
  | `POST, [ id; "delete" ] ->
      require_principal (fun principal -> delete_form backend principal id)
  | (`GET | `HEAD), [ id; "content" ] ->
      require_principal (fun principal ->
          Content.download backend principal request id)
  | `GET, [ "admin" ] ->
      require_principal (fun principal ->
          if principal.user.role = "admin" then admin_page backend principal
          else
            html_reply ~status:`Forbidden
              (page ~user:principal.user ~title:"Forbidden - discstore"
                 "<p>Admin required.</p>"))
  | `GET, [ id ] ->
      require_principal (fun principal -> object_page backend principal id)
  | _ ->
      html_reply ~status:`Not_found
        (page ~title:"Not found - discstore" "<p>Not found.</p>")
