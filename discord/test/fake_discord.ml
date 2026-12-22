type forced = { status : int; body : string; headers : (string * string) list }
type action = Continue | Respond of forced | Create_then_delay of float

type request_info = {
  method_ : string;
  path : string;
  headers : (string * string) list;
  body : string;
  json : Yojson.Safe.t option;
  files : (string * string) list;
  nonce : string option;
  channel_id : string option;
  message_id : string option;
  query : (string * string) list;
  at : float;
}

type attachment = {
  id : string;
  filename : string;
  content : string;
  message_id : string;
  channel_id : string;
  mutable token : string;
  mutable url : string;
  mutable ex : float option;
  mutable valid : bool;
}

type message = {
  id : string;
  channel_id : string;
  nonce : string option;
  created_at : float;
  mutable attachments : attachment list;
  mutable deleted : bool;
}

type bucket = { mutable remaining : int; mutable reset_at : float }
type rate_limit = { limit : int; window : float }

type t = {
  port : int;
  now_fn : unit -> float;
  sleep_fn : float -> unit;
  messages : (string, message) Hashtbl.t;
  by_nonce : (string * string, string) Hashtbl.t;
  tokens : (string, attachment) Hashtbl.t;
  mutable next_id : int;
  mutable requests : request_info list;
  mutable cdn_requests : (string * int * float) list;
  mutable get_message_calls : (string * string) list;
  mutable bulk_deletes : (string * string list) list;
  mutable single_deletes : (string * string) list;
  mutable duplicates : int;
  mutable intercept : (request_info -> action) option;
  mutable attachment_cap : int option;
  mutable url_lifetime : float;
  mutable rotate_on_fetch : bool;
  mutable rate_limit : rate_limit option;
  rate_buckets : (string, bucket) Hashtbl.t;
}

let now fake = fake.now_fn ()

let create ~port ~clock =
  {
    port;
    now_fn = (fun () -> Eio.Time.now clock);
    sleep_fn = (fun delay -> Eio.Time.sleep clock delay);
    messages = Hashtbl.create 32;
    by_nonce = Hashtbl.create 32;
    tokens = Hashtbl.create 64;
    next_id = 1000;
    requests = [];
    cdn_requests = [];
    get_message_calls = [];
    bulk_deletes = [];
    single_deletes = [];
    duplicates = 0;
    intercept = None;
    attachment_cap = None;
    url_lifetime = 86400.0;
    rotate_on_fetch = true;
    rate_limit = None;
    rate_buckets = Hashtbl.create 16;
  }

let endpoint fake = Printf.sprintf "http://127.0.0.1:%d" fake.port
let requests fake = fake.requests
let cdn_requests fake = fake.cdn_requests
let get_message_calls fake = fake.get_message_calls

let messages fake =
  Hashtbl.fold (fun _ message acc -> message :: acc) fake.messages []

let message_count fake = Hashtbl.length fake.messages

let find_substring haystack needle start =
  let hay_len = String.length haystack in
  let needle_len = String.length needle in
  if needle_len = 0 then Some start
  else
    let rec loop index =
      if index + needle_len > hay_len then None
      else if String.sub haystack index needle_len = needle then Some index
      else loop (index + 1)
    in
    loop start

let starts_with ~prefix value =
  let prefix_len = String.length prefix in
  String.length value >= prefix_len && String.sub value 0 prefix_len = prefix

let split_lines value =
  let rec loop start acc =
    match find_substring value "\r\n" start with
    | None ->
        let tail = String.sub value start (String.length value - start) in
        List.rev (tail :: acc)
    | Some index ->
        let line = String.sub value start (index - start) in
        loop (index + 2) (line :: acc)
  in
  loop 0 []

let parse_headers lines =
  List.filter_map
    (fun line ->
      match String.index_opt line ':' with
      | None -> None
      | Some index ->
          let key = String.sub line 0 index |> String.trim in
          let value =
            String.sub line (index + 1) (String.length line - index - 1)
            |> String.trim
          in
          Some (key, value))
    lines

let header_value headers name =
  let name = String.lowercase_ascii name in
  List.find_map
    (fun (key, value) ->
      if String.lowercase_ascii key = name then Some value else None)
    headers

let disposition_value headers field =
  match header_value headers "content-disposition" with
  | None -> None
  | Some disposition -> (
      let marker = field ^ "=\"" in
      match find_substring disposition marker 0 with
      | None -> None
      | Some index -> (
          let start = index + String.length marker in
          match find_substring disposition "\"" start with
          | None -> None
          | Some stop -> Some (String.sub disposition start (stop - start))))

let parse_multipart content_type body =
  let boundary =
    match find_substring content_type "boundary=" 0 with
    | None -> failwith "fake: multipart request has no boundary"
    | Some index -> (
        let start = index + String.length "boundary=" in
        let rest =
          String.sub content_type start (String.length content_type - start)
        in
        match String.index_opt rest ';' with
        | Some stop -> String.trim (String.sub rest 0 stop)
        | None -> String.trim rest)
  in
  let delimiter = "--" ^ boundary in
  let next_delimiter = "\r\n" ^ delimiter in
  let body_len = String.length body in
  let rec loop position payload files =
    match find_substring body next_delimiter position with
    | None -> (payload, List.rev files)
    | Some stop ->
        let part = String.sub body position (stop - position) in
        let after = stop + String.length next_delimiter in
        let finished =
          after + 2 <= body_len && String.sub body after 2 = "--"
        in
        let next_position =
          if finished then after
          else if after + 2 <= body_len && String.sub body after 2 = "\r\n" then
            after + 2
          else after
        in
        let payload, files =
          match find_substring part "\r\n\r\n" 0 with
          | None -> (payload, files)
          | Some split -> (
              let header_text = String.sub part 0 split in
              let content =
                String.sub part (split + 4) (String.length part - (split + 4))
              in
              let headers = parse_headers (split_lines header_text) in
              let name = disposition_value headers "name" in
              let filename = disposition_value headers "filename" in
              match (name, filename) with
              | Some "payload_json", _ ->
                  let payload =
                    try Some (Yojson.Safe.from_string content) with _ -> None
                  in
                  (payload, files)
              | _, Some filename -> (payload, (filename, content) :: files)
              | _ -> (payload, files))
        in
        if finished then (payload, List.rev files)
        else loop next_position payload files
  in
  match find_substring body delimiter 0 with
  | None -> (None, [])
  | Some index ->
      let after = index + String.length delimiter in
      if after + 2 <= body_len && String.sub body after 2 = "--" then (None, [])
      else
        let start =
          if after + 2 <= body_len && String.sub body after 2 = "\r\n" then
            after + 2
          else after
        in
        loop start None []

let json_field name = function
  | Some (`Assoc fields) -> List.assoc_opt name fields
  | _ -> None

let json_string name json =
  match json_field name json with
  | Some (`String value) -> Some value
  | _ -> None

let json_messages json =
  match json_field "messages" json with
  | Some (`List values) ->
      List.filter_map
        (function `String value -> Some value | _ -> None)
        values
  | _ -> []

let hex_seconds value = Printf.sprintf "%Lx" (Int64.of_float (floor value))

let new_token fake =
  let value = fake.next_id in
  fake.next_id <- value + 1;
  string_of_int value

let attachment_url fake token filename ex =
  Printf.sprintf "%s/cdn/%s/%s?ex=%s&is=%s&hm=fake" (endpoint fake) token
    filename (hex_seconds ex)
    (hex_seconds (now fake))

let rotate_attachment fake attachment =
  attachment.valid <- false;
  let token = new_token fake in
  let ex = now fake +. fake.url_lifetime in
  attachment.token <- token;
  attachment.url <- attachment_url fake token attachment.filename ex;
  attachment.ex <- Some ex;
  attachment.valid <- true;
  Hashtbl.replace fake.tokens token attachment

let rotate_message fake message =
  List.iter (rotate_attachment fake) message.attachments

let user_json =
  `Assoc
    [
      ("id", `String "1");
      ("username", `String "fakebot");
      ("discriminator", `String "0000");
      ("bot", `Bool true);
    ]

let attachment_json (attachment : attachment) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String attachment.id);
      ("filename", `String attachment.filename);
      ("size", `Int (String.length attachment.content));
      ("url", `String attachment.url);
      ("proxy_url", `String attachment.url);
      ("content_type", `String "application/octet-stream");
    ]

let iso_of_unix value =
  let days = int_of_float (floor (value /. 86400.0)) in
  let seconds = value -. (float_of_int days *. 86400.0) in
  let z = days + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let y = yoe + (era * 400) in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = mp + if mp < 10 then 3 else -9 in
  let y = if m <= 2 then y + 1 else y in
  let total = int_of_float (floor seconds) in
  let hour = total / 3600 in
  let minute = total mod 3600 / 60 in
  let second = total mod 60 in
  let milli = int_of_float ((seconds -. floor seconds) *. 1000.0) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" y m d hour minute second
    milli

let message_json (message : message) : Yojson.Safe.t =
  let base =
    [
      ("id", `String message.id);
      ("channel_id", `String message.channel_id);
      ("content", `String "");
      ("timestamp", `String (iso_of_unix message.created_at));
      ("author", user_json);
      ("attachments", `List (List.map attachment_json message.attachments));
    ]
  in
  let fields =
    match message.nonce with
    | None -> base
    | Some nonce -> base @ [ ("nonce", `String nonce) ]
  in
  `Assoc fields

let json_response ?(headers = []) status json =
  {
    status;
    body = Yojson.Safe.to_string json;
    headers = ("content-type", "application/json") :: headers;
  }

let text_response ?(headers = []) status body =
  { status; body; headers = ("content-type", "text/plain") :: headers }

let mark_message_deleted fake message =
  message.deleted <- true;
  List.iter (fun attachment -> attachment.valid <- false) message.attachments;
  if Option.is_some message.nonce then
    match message.nonce with
    | Some nonce -> Hashtbl.remove fake.by_nonce (message.channel_id, nonce)
    | None -> ()

let route_key method_ path =
  let segments = String.split_on_char '/' path in
  String.concat "/"
    (method_
    ::
    (match segments with
    | [ ""; "channels"; channel; "messages"; _ ] ->
        [ "channels"; channel; "messages"; ":id" ]
    | _ -> segments))

let apply_rate_limit fake method_ path =
  match fake.rate_limit with
  | None -> ([], false, 0.0)
  | Some config ->
      let key = route_key method_ path in
      let current = now fake in
      let bucket =
        match Hashtbl.find_opt fake.rate_buckets key with
        | Some bucket -> bucket
        | None ->
            let bucket =
              { remaining = config.limit; reset_at = current +. config.window }
            in
            Hashtbl.replace fake.rate_buckets key bucket;
            bucket
      in
      if current >= bucket.reset_at then begin
        bucket.remaining <- config.limit;
        bucket.reset_at <- current +. config.window
      end;
      let reset_after = max 0.0 (bucket.reset_at -. current) in
      let common =
        [
          ("x-ratelimit-limit", string_of_int config.limit);
          ("x-ratelimit-reset-after", Printf.sprintf "%.3f" reset_after);
          ( "x-ratelimit-bucket",
            "fake-"
            ^ String.map (fun c -> if c = ' ' || c = '/' then '-' else c) key );
        ]
      in
      if bucket.remaining <= 0 then
        let retry_after = max 0.001 reset_after in
        let headers =
          ("retry-after", Printf.sprintf "%.3f" retry_after)
          :: ("x-ratelimit-remaining", "0")
          :: ("x-ratelimit-scope", "user")
          :: common
        in
        (headers, true, retry_after)
      else begin
        bucket.remaining <- bucket.remaining - 1;
        let headers =
          ("x-ratelimit-remaining", string_of_int bucket.remaining) :: common
        in
        (headers, false, 0.0)
      end

let handle_api fake info =
  let method_ = info.method_ in
  let path = info.path in
  let segments =
    String.split_on_char '/' path |> List.filter (fun segment -> segment <> "")
  in
  match (method_, segments) with
  | "POST", [ "channels"; _; "messages" ]
    when match info.nonce with
         | Some nonce -> String.length nonce > 25
         | None -> false ->
      json_response 400
        (`Assoc
           [
             ("message", `String "Invalid Form Body");
             ("code", `Int 50035);
             ( "errors",
               `Assoc
                 [
                   ( "nonce",
                     `Assoc
                       [
                         ( "_errors",
                           `List
                             [
                               `Assoc
                                 [
                                   ("code", `String "NONCE_TYPE_TOO_LONG");
                                   ( "message",
                                     `String "Must be 25 or fewer in length." );
                                 ];
                             ] );
                       ] );
                 ] );
           ])
  | "POST", [ "channels"; channel_id; "messages" ] -> (
      let existing =
        match fake.attachment_cap with
        | Some cap
          when List.exists
                 (fun (_, content) -> String.length content > cap)
                 info.files ->
            Some
              (json_response 413
                 (`Assoc
                    [
                      ("message", `String "Request entity too large");
                      ("code", `Int 40005);
                    ]))
        | _ -> (
            match info.nonce with
            | Some nonce -> (
                match Hashtbl.find_opt fake.by_nonce (channel_id, nonce) with
                | Some message_id -> (
                    match Hashtbl.find_opt fake.messages message_id with
                    | Some message when not message.deleted ->
                        fake.duplicates <- fake.duplicates + 1;
                        Some (json_response 200 (message_json message))
                    | _ ->
                        Hashtbl.remove fake.by_nonce (channel_id, nonce);
                        None)
                | None -> None)
            | None -> None)
      in
      match existing with
      | Some response -> response
      | None ->
          let message_id = new_token fake in
          let attachments =
            List.map
              (fun (filename, content) ->
                let id = new_token fake in
                let token = new_token fake in
                let ex = now fake +. fake.url_lifetime in
                let url = attachment_url fake token filename ex in
                let attachment =
                  {
                    id;
                    filename;
                    content;
                    message_id;
                    channel_id;
                    token;
                    url;
                    ex = Some ex;
                    valid = true;
                  }
                in
                Hashtbl.replace fake.tokens token attachment;
                attachment)
              info.files
          in
          let message =
            {
              id = message_id;
              channel_id;
              nonce = info.nonce;
              created_at = now fake;
              attachments;
              deleted = false;
            }
          in
          Hashtbl.replace fake.messages message_id message;
          (match info.nonce with
          | Some nonce ->
              Hashtbl.replace fake.by_nonce (channel_id, nonce) message_id
          | None -> ());
          json_response 200 (message_json message))
  | "GET", [ "channels"; channel_id; "messages" ] ->
      let limit =
        match List.assoc_opt "limit" info.query with
        | Some value -> (
            match int_of_string_opt value with
            | Some n -> max 1 (min 100 n)
            | None -> 50)
        | None -> 50
      in
      let before = List.assoc_opt "before" info.query in
      let after = List.assoc_opt "after" info.query in
      let compare_id a b =
        match (Int64.of_string_opt a, Int64.of_string_opt b) with
        | Some x, Some y -> Int64.compare x y
        | _ -> String.compare a b
      in
      let messages =
        Hashtbl.fold
          (fun _ message acc ->
            if message.channel_id = channel_id && not message.deleted then
              message :: acc
            else acc)
          fake.messages []
        |> List.filter (fun message ->
            (match before with
              | Some value -> compare_id message.id value < 0
              | None -> true)
            &&
            match after with
            | Some value -> compare_id message.id value > 0
            | None -> true)
        |> List.sort (fun a b -> compare_id b.id a.id)
        |> fun items ->
        let rec take n acc = function
          | [] -> List.rev acc
          | _ when n <= 0 -> List.rev acc
          | item :: rest -> take (n - 1) (item :: acc) rest
        in
        take limit [] items
      in
      json_response 200 (`List (List.map message_json messages))
  | "GET", [ "channels"; channel_id; "messages"; message_id ] -> (
      fake.get_message_calls <-
        fake.get_message_calls @ [ (channel_id, message_id) ];
      match Hashtbl.find_opt fake.messages message_id with
      | Some message when not message.deleted ->
          if fake.rotate_on_fetch then rotate_message fake message;
          json_response 200 (message_json message)
      | _ ->
          json_response 404
            (`Assoc
               [ ("message", `String "Unknown Message"); ("code", `Int 10008) ])
      )
  | "DELETE", [ "channels"; channel_id; "messages"; message_id ] -> (
      fake.single_deletes <- fake.single_deletes @ [ (channel_id, message_id) ];
      match Hashtbl.find_opt fake.messages message_id with
      | Some message when not message.deleted ->
          mark_message_deleted fake message;
          text_response 204 ""
      | _ ->
          json_response 404
            (`Assoc
               [ ("message", `String "Unknown Message"); ("code", `Int 10008) ])
      )
  | "POST", [ "channels"; channel_id; "messages"; "bulk-delete" ] ->
      let message_ids = json_messages info.json in
      fake.bulk_deletes <- fake.bulk_deletes @ [ (channel_id, message_ids) ];
      List.iter
        (fun message_id ->
          match Hashtbl.find_opt fake.messages message_id with
          | Some message when not message.deleted ->
              mark_message_deleted fake message
          | _ -> ())
        message_ids;
      text_response 204 ""
  | _ ->
      json_response 404
        (`Assoc [ ("message", `String "not found"); ("code", `Int 0) ])

let handle_cdn fake path =
  fake.cdn_requests <- fake.cdn_requests @ [ (path, 0, now fake) ];
  let segments =
    String.split_on_char '/' path |> List.filter (fun segment -> segment <> "")
  in
  match segments with
  | [ "cdn"; token; _ ] -> (
      match Hashtbl.find_opt fake.tokens token with
      | Some attachment
        when attachment.valid
             &&
             match attachment.ex with
             | Some expires -> expires > now fake
             | None -> true -> (
          match Hashtbl.find_opt fake.messages attachment.message_id with
          | Some message when not message.deleted ->
              text_response 200 attachment.content
          | _ -> text_response 403 "forbidden")
      | _ -> text_response 403 "forbidden")
  | _ -> text_response 404 "not found"

let parse_request fake request body =
  let headers = Http.Header.to_list (Http.Request.headers request) in
  let resource = Http.Request.resource request in
  let uri = Uri.of_string resource in
  let path = Uri.path uri in
  let query =
    Uri.query uri
    |> List.filter_map (fun (key, values) ->
        match values with value :: _ -> Some (key, value) | [] -> None)
  in
  let method_ = Http.Method.to_string (Http.Request.meth request) in
  let content_type =
    Option.value
      (header_value headers "content-type")
      ~default:"application/octet-stream"
  in
  let json, files =
    if starts_with ~prefix:"multipart/form-data" content_type then
      let payload, files = parse_multipart content_type body in
      (payload, files)
    else if String.trim body <> "" then
      let json = try Some (Yojson.Safe.from_string body) with _ -> None in
      (json, [])
    else (None, [])
  in
  let segments =
    String.split_on_char '/' path |> List.filter (fun segment -> segment <> "")
  in
  let channel_id, message_id =
    match segments with
    | [ "channels"; channel; "messages"; message ] ->
        (Some channel, Some message)
    | "channels" :: channel :: _ -> (Some channel, None)
    | _ -> (None, None)
  in
  let nonce = json_string "nonce" json in
  {
    method_;
    path;
    headers;
    body;
    json;
    files;
    nonce;
    channel_id;
    message_id;
    query;
    at = now fake;
  }

let respond writer (response : forced) =
  Cohttp_eio.Server.respond
    ~status:(Http.Status.of_int response.status)
    ~headers:(Http.Header.of_list response.headers)
    ~body:(Cohttp_eio.Body.of_string response.body)
    () writer

let start ~sw ~net ~clock =
  let socket =
    Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | _ -> failwith "fake: unexpected listening address"
  in
  let fake = create ~port ~clock in
  let callback _conn request body writer =
    let body =
      Eio.Buf_read.parse_exn
        ~max_size:(128 * 1024 * 1024)
        Eio.Buf_read.take_all body
    in
    let info = parse_request fake request body in
    let is_cdn = starts_with ~prefix:"/cdn/" info.path in
    if is_cdn then respond writer (handle_cdn fake info.path)
    else begin
      fake.requests <- fake.requests @ [ info ];
      let action =
        match fake.intercept with
        | Some intercept -> intercept info
        | None -> Continue
      in
      match action with
      | Respond forced -> respond writer forced
      | Create_then_delay delay ->
          let headers, limited, retry_after =
            apply_rate_limit fake info.method_ info.path
          in
          let response =
            if limited then
              json_response
                ~headers:(("x-ratelimit-scope", "user") :: headers)
                429
                (`Assoc
                   [
                     ("message", `String "You are being rate limited.");
                     ("retry_after", `Float retry_after);
                     ("global", `Bool false);
                   ])
            else
              let response = handle_api fake info in
              { response with headers = response.headers @ headers }
          in
          fake.sleep_fn delay;
          respond writer response
      | Continue ->
          let headers, limited, retry_after =
            apply_rate_limit fake info.method_ info.path
          in
          let response =
            if limited then
              json_response ~headers 429
                (`Assoc
                   [
                     ("message", `String "You are being rate limited.");
                     ("retry_after", `Float retry_after);
                     ("global", `Bool false);
                   ])
            else
              let response = handle_api fake info in
              { response with headers = response.headers @ headers }
          in
          respond writer response
    end
  in
  let server = Cohttp_eio.Server.make ~callback () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      (Cohttp_eio.Server.run ~on_error:(fun _ -> ()) socket server : unit);
      `Stop_daemon);
  fake

let expire_attachment fake attachment =
  attachment.valid <- false;
  ignore fake

let expire_message fake message_id =
  match Hashtbl.find_opt fake.messages message_id with
  | None -> ()
  | Some message ->
      List.iter
        (fun attachment -> attachment.valid <- false)
        message.attachments

let delete_message fake message_id =
  match Hashtbl.find_opt fake.messages message_id with
  | None -> ()
  | Some message -> mark_message_deleted fake message
