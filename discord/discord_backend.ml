type error =
  | Rate_limited of {
      retry_after : float;
      global : bool;
      scope : string option;
    }
  | Timeout of { method_ : string; path : string }
  | Network of { method_ : string; path : string; message : string }
  | Server_error of { status : int }
  | Unauthorized of { status : int }
  | Http_413 of { status : int; code : int option }
  | Too_large of { status : int; code : int option; max_file_bytes : int }
  | NotFound of { status : int; code : int option; body : string }
  | Http_4xx of { status : int; code : int option; body : string }
  | Poisoned of { names : string list; reason : string }
  | Quarantined of { name : string; reason : string }
  | Message_deleted of { channel_id : string; message_id : string }
  | Unhealthy of { status : int option; reason : string }
  | Invalid_location of string
  | Protocol of string
  | Cdn_error of { status : int option; message : string }

type runtime = {
  rest : Discord.Rest.t;
  scheduler : Rate_scheduler.t;
  cdn : Cdn.t;
  now : unit -> float;
  sleep : float -> unit;
}

type t = {
  mutable runtime : runtime option;
  lazy_token : string option;
  endpoint : string option;
  timeout : float option;
  pooling : bool option;
  max_connections : int option;
  idle_timeout : float option;
  channel_ids : string list;
  resolve_channel : (unit -> (string, error) result) option;
  batch_size : int;
  max_in_flight_per_channel : int;
  max_global_in_flight : int;
  global_rps : int;
  max_attempts : int;
  max_rate_attempts : int;
  backoff_base : float;
  backoff_max : float;
  jitter : float;
  url_refresh_margin : float;
  catalog : Discstore.Catalog.t option;
  volume_id : string option;
  cache : Url_cache.t;
  mutable healthy : bool;
  mutable unhealthy_reason : string option;
  mutable max_file_bytes : int;
}

type batch = {
  size_limit : int;
  mutable pending : (string * string) list;
  mutable completed : string list;
  mutable results : string list option;
}

let default_max_file_bytes = 20 * 1024 * 1024

let error_to_string = function
  | Rate_limited { retry_after; global; scope } ->
      Printf.sprintf "rate limited (retry_after=%.3f global=%b scope=%s)"
        retry_after global
        (Option.value scope ~default:"")
  | Timeout { method_; path } -> "timeout: " ^ method_ ^ " " ^ path
  | Network { method_; path; message } ->
      "network error: " ^ method_ ^ " " ^ path ^ ": " ^ message
  | Server_error { status } -> Printf.sprintf "server error: HTTP %d" status
  | Unauthorized { status } ->
      Printf.sprintf "unauthorized: HTTP %d (volume unhealthy)" status
  | Http_413 { status; code } ->
      Printf.sprintf "request entity too large: HTTP %d code=%s" status
        (Option.fold ~none:"?" ~some:string_of_int code)
  | Too_large { status; code; max_file_bytes } ->
      Printf.sprintf
        "request entity too large: HTTP %d code=%s; max_file_bytes shrunk to \
         %d; re-chunk and retry"
        status
        (Option.fold ~none:"?" ~some:string_of_int code)
        max_file_bytes
  | NotFound { status; code; body } ->
      Printf.sprintf "not found: HTTP %d code=%s body=%s" status
        (Option.fold ~none:"?" ~some:string_of_int code)
        body
  | Http_4xx { status; code; body } ->
      Printf.sprintf "rejected: HTTP %d code=%s body=%s" status
        (Option.fold ~none:"?" ~some:string_of_int code)
        body
  | Poisoned { names; reason } ->
      "poisoned " ^ String.concat "," names ^ ": " ^ reason
  | Quarantined { name; reason } -> "quarantined " ^ name ^ ": " ^ reason
  | Message_deleted { channel_id; message_id } ->
      Printf.sprintf "message deleted: channel=%s message=%s" channel_id
        message_id
  | Unhealthy { status; reason } ->
      Printf.sprintf "volume unhealthy%s: %s"
        (match status with
        | None -> ""
        | Some s -> " (HTTP " ^ string_of_int s ^ ")")
        reason
  | Invalid_location location -> "invalid location: " ^ location
  | Protocol message -> "protocol error: " ^ message
  | Cdn_error { status; message } ->
      Printf.sprintf "cdn error%s: %s"
        (match status with
        | None -> ""
        | Some status -> " (HTTP " ^ string_of_int status ^ ")")
        message

let truncate value =
  if String.length value <= 200 then value else String.sub value 0 200 ^ "..."

let parse_error_code body =
  try
    match Yojson.Safe.from_string body with
    | `Assoc fields -> (
        match List.assoc_opt "code" fields with
        | Some (`Int code) -> Some code
        | Some (`Intlit value) -> int_of_string_opt value
        | _ -> None)
    | _ -> None
  with _ -> None

let parse_json_member name body =
  try
    match Yojson.Safe.from_string body with
    | `Assoc fields -> List.assoc_opt name fields
    | _ -> None
  with _ -> None

let classify_rest_error (error : Discord.Rest.error) =
  match error with
  | Rate_limited { retry_after; global; scope } ->
      Rate_limited { retry_after; global; scope }
  | Timeout { method_; path } -> Timeout { method_; path }
  | Network { method_; path; message } -> Network { method_; path; message }
  | Http { status; body; _ } ->
      let code = parse_error_code body in
      let short_body = truncate body in
      if status = 401 || status = 403 then Unauthorized { status }
      else if status = 413 then Http_413 { status; code }
      else if status = 404 then NotFound { status; code; body = short_body }
      else if status >= 500 then Server_error { status }
      else if status >= 400 then Http_4xx { status; code; body = short_body }
      else Protocol (Printf.sprintf "unexpected HTTP status %d" status)

let current_volume_id t =
  match t.resolve_channel with
  | Some _ -> (
      match t.catalog with
      | None -> t.volume_id
      | Some catalog ->
          Option.map
            (fun (volume : Discstore.Catalog.volume) -> volume.id)
            (Discstore.Catalog.pick_volume catalog))
  | None -> t.volume_id

let mark_unhealthy t ~status =
  t.healthy <- false;
  let reason = Printf.sprintf "HTTP %d" status in
  t.unhealthy_reason <- Some reason;
  Discstore.Metrics.incr
    ~labels:[ ("status", string_of_int status) ]
    ~help:"Discord rejections that marked the backend unhealthy"
    "discstore_discord_unauthorized_total";
  Discstore.Log.error "volume_unhealthy"
    [
      ("status", `Int status);
      ( "volume",
        match current_volume_id t with Some id -> `String id | None -> `Null );
    ];
  match (t.catalog, current_volume_id t) with
  | Some catalog, Some volume_id -> (
      try
        Discstore.Catalog.set_volume_health catalog ~id:volume_id
          ~health:"unhealthy"
      with _ -> ())
  | _ -> ()

let build_runtime t ~sw ~net ~clock ~token () =
  let rest =
    Discord.Rest.create ?endpoint:t.endpoint ?timeout:t.timeout
      ?pooling:t.pooling ?max_connections:t.max_connections
      ?idle_timeout:t.idle_timeout ~sw ~net ~clock ~token ()
  in
  let now () = Eio.Time.now clock in
  let sleep delay = Eio.Time.sleep clock delay in
  let scheduler =
    Rate_scheduler.create ~rest ~channels:t.channel_ids
      ~max_in_flight_per_channel:t.max_in_flight_per_channel
      ~max_global_in_flight:t.max_global_in_flight ~global_rps:t.global_rps ~now
      ~sleep
  in
  let cdn =
    Cdn.create ~sw ~net ~clock
      ~timeout:(Option.value t.timeout ~default:30.0)
      ()
  in
  { rest; scheduler; cdn; now; sleep }

let make_base ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout
    ?(channel_id = "") ?(channels = []) ?resolve_channel ?(batch_size = 10)
    ?(max_in_flight_per_channel = 2) ?(max_global_in_flight = 20)
    ?(global_rps = 40) ?(max_attempts = 3) ?(max_rate_attempts = 20)
    ?(backoff_base = 0.1) ?(backoff_max = 5.0) ?(jitter = 0.1)
    ?(url_refresh_margin = 300.0) ?max_file_bytes ?catalog ?volume_id
    ?lazy_token () =
  let channel_ids =
    match channels with
    | [] -> if channel_id = "" then [] else [ channel_id ]
    | channels ->
        if List.exists (fun id -> id = "") channels then
          invalid_arg "discord channel ids must not be empty";
        if List.length (List.sort_uniq compare channels) <> List.length channels
        then invalid_arg "discord channel ids must be unique";
        channels
  in
  if channel_ids = [] && resolve_channel = None then
    invalid_arg "discord backend requires a channel_id";
  if batch_size < 1 || batch_size > 10 then
    invalid_arg "discord batch_size must be between 1 and 10";
  if max_in_flight_per_channel < 1 then
    invalid_arg "discord max_in_flight_per_channel must be positive";
  if max_global_in_flight < 1 then
    invalid_arg "discord max_global_in_flight must be positive";
  if global_rps < 1 then invalid_arg "discord global_rps must be positive";
  if max_attempts < 1 then invalid_arg "discord max_attempts must be positive";
  if max_rate_attempts < 1 then
    invalid_arg "discord max_rate_attempts must be positive";
  let max_file_bytes =
    match (max_file_bytes, catalog, volume_id) with
    | Some value, _, _ -> value
    | None, Some catalog, Some volume_id -> (
        match Discstore.Catalog.get_volume catalog volume_id with
        | Some volume -> volume.Discstore.Catalog.max_file_bytes
        | None -> default_max_file_bytes)
    | None, _, _ -> default_max_file_bytes
  in
  if max_file_bytes < 5 then
    invalid_arg "discord max_file_bytes must be at least 5";
  let cache = Url_cache.create catalog in
  {
    runtime = None;
    lazy_token;
    endpoint;
    timeout;
    pooling;
    max_connections;
    idle_timeout;
    channel_ids;
    resolve_channel;
    batch_size;
    max_in_flight_per_channel;
    max_global_in_flight;
    global_rps;
    max_attempts;
    max_rate_attempts;
    backoff_base;
    backoff_max;
    jitter;
    url_refresh_margin;
    catalog;
    volume_id;
    cache;
    healthy = true;
    unhealthy_reason = None;
    max_file_bytes;
  }

let create ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout
    ?channel_id ?channels ?resolve_channel ?batch_size
    ?max_in_flight_per_channel ?max_global_in_flight ?global_rps ?max_attempts
    ?max_rate_attempts ?backoff_base ?backoff_max ?jitter ?url_refresh_margin
    ?max_file_bytes ?catalog ?volume_id ~sw ~net ~clock ~token () =
  let t =
    make_base ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout
      ?channel_id ?channels ?resolve_channel ?batch_size
      ?max_in_flight_per_channel ?max_global_in_flight ?global_rps ?max_attempts
      ?max_rate_attempts ?backoff_base ?backoff_max ?jitter ?url_refresh_margin
      ?max_file_bytes ?catalog ?volume_id ()
  in
  let runtime = build_runtime t ~sw ~net ~clock ~token () in
  { t with runtime = Some runtime }

let strip_token = function
  | None -> None
  | Some value ->
      let value = String.trim value in
      if value = "" then None else Some value

let create_from_env ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout
    ?channel_id ?channels ?resolve_channel ?batch_size
    ?max_in_flight_per_channel ?max_global_in_flight ?global_rps ?max_attempts
    ?max_rate_attempts ?backoff_base ?backoff_max ?jitter ?url_refresh_margin
    ?max_file_bytes ?catalog ?volume_id ~sw ~net ~clock () =
  match strip_token (Sys.getenv_opt "DISCORD_TOKEN") with
  | None -> invalid_arg "DISCORD_TOKEN is not set"
  | Some token ->
      create ?endpoint ?timeout ?pooling ?max_connections ?idle_timeout
        ?channel_id ?channels ?resolve_channel ?batch_size
        ?max_in_flight_per_channel ?max_global_in_flight ?global_rps
        ?max_attempts ?max_rate_attempts ?backoff_base ?backoff_max ?jitter
        ?url_refresh_margin ?max_file_bytes ?catalog ?volume_id ~sw ~net ~clock
        ~token ()

let with_runtime t f =
  match t.runtime with
  | Some runtime -> f runtime
  | None ->
      let token =
        match t.lazy_token with
        | Some token -> token
        | None -> invalid_arg "discord backend was not created with a runtime"
      in
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let runtime =
        build_runtime t ~sw ~net:(Eio.Stdenv.net env)
          ~clock:(Eio.Stdenv.clock env) ~token ()
      in
      f runtime

let healthy t = t.healthy
let max_file_bytes t = t.max_file_bytes
let batch_size t = t.batch_size
let clear_quarantine ?name t = Url_cache.clear_quarantine t.cache ?name ()
let jitter_amount t = if t.jitter <= 0. then 0. else Random.float t.jitter

let backoff_delay t attempt =
  let exponent = float_of_int (max 0 (attempt - 1)) in
  let base = t.backoff_base *. (2. ** exponent) in
  min t.backoff_max base +. jitter_amount t

let record_rate_limited ~global =
  Discstore.Metrics.incr
    ~labels:[ ("global", string_of_bool global) ]
    ~help:"Discord 429 responses" "discstore_discord_rate_limited_total"

let record_retry error =
  let reason =
    match error with
    | Timeout _ -> "timeout"
    | Network _ -> "network"
    | Server_error _ -> "server_error"
    | _ -> "other"
  in
  Discstore.Metrics.incr
    ~labels:[ ("reason", reason) ]
    ~help:"Discord requests retried after a transient error"
    "discstore_discord_retries_total"

let call_once ?(mark_unhealthy_on_auth = true) t runtime ~channel_id ~meth ~path
    f =
  if not t.healthy then
    Error
      (Unhealthy
         {
           status = None;
           reason = Option.value t.unhealthy_reason ~default:"marked unhealthy";
         })
  else
    Rate_scheduler.with_slot runtime.scheduler ~channel_id ~meth ~path
      (fun () ->
        match Discord.Rest.catch f with
        | Ok value -> Ok value
        | Error error -> (
            let error = classify_rest_error error in
            match error with
            | Unauthorized { status } ->
                if mark_unhealthy_on_auth then mark_unhealthy t ~status;
                Error error
            | _ -> Error error))

let rec request_with_retry t runtime ~channel_id ~meth ~path ~attempts
    ~rate_attempts f =
  match call_once t runtime ~channel_id ~meth ~path f with
  | Ok value -> Ok value
  | Error (Rate_limited { retry_after; global; _ } as error) ->
      Rate_scheduler.record_rate_limit runtime.scheduler ~channel_id
        ~retry_after ~global;
      record_rate_limited ~global;
      if rate_attempts >= t.max_rate_attempts then Error error
      else begin
        runtime.sleep (max 0. retry_after +. jitter_amount t);
        request_with_retry t runtime ~channel_id ~meth ~path ~attempts
          ~rate_attempts:(rate_attempts + 1) f
      end
  | Error ((Timeout _ | Network _ | Server_error _) as error) ->
      if attempts >= t.max_attempts then Error error
      else begin
        record_retry error;
        runtime.sleep (backoff_delay t attempts);
        request_with_retry t runtime ~channel_id ~meth ~path
          ~attempts:(attempts + 1) ~rate_attempts f
      end
  | Error error -> Error error

let shrink_max_file_bytes t ~offending_size =
  let old = t.max_file_bytes in
  let half = max 5 (old / 2) in
  let candidate =
    if offending_size > 0 && offending_size < half then max 5 offending_size
    else half
  in
  let next = if old <= 5 then 5 else min (old - 1) candidate in
  t.max_file_bytes <- next;
  (match (t.catalog, current_volume_id t) with
  | Some catalog, Some volume_id -> (
      try
        Discstore.Catalog.execute catalog
          "UPDATE volumes SET max_file_bytes = ? WHERE id = ?"
          [ Discstore.Catalog.d_int next; Discstore.Catalog.d_text volume_id ]
      with _ -> ())
  | _ -> ());
  next

let split_size count =
  if count <= 1 then 1
  else if count <= 2 then 1
  else if count <= 5 then 2
  else 5

let split_items items =
  let rec take count acc rest =
    match (count, rest) with
    | 0, _ | _, [] -> (List.rev acc, rest)
    | count, item :: rest -> take (count - 1) (item :: acc) rest
  in
  let rec loop acc rest =
    match rest with
    | [] -> List.rev acc
    | _ ->
        let group, tail = take (split_size (List.length rest)) [] rest in
        loop (group :: acc) tail
  in
  loop [] items

let file_entries_of_message message =
  Discord.Message.attachments message
  |> List.filter_map (fun (attachment : Discord.Attachment.t) ->
      match
        (Discord.Attachment.id attachment, Discord.Attachment.url attachment)
      with
      | Some id, Some url ->
          Some
            {
              Url_cache.attachment_id = id;
              filename = Discord.Attachment.name attachment;
              url;
              expires_at = Discord.Attachment.expires_at attachment;
            }
      | _ -> None)

let locations_of_message t ~channel_id ~items message =
  let message_id = Discord.Message.id message in
  let attachments = Discord.Message.attachments message in
  let indexed_attachments =
    List.mapi (fun index attachment -> (index, attachment)) attachments
  in
  let used = Hashtbl.create (List.length attachments + 1) in
  let find_attachment index name =
    match
      List.find_opt
        (fun (attachment_index, attachment) ->
          Discord.Attachment.name attachment = name
          && not (Hashtbl.mem used attachment_index))
        indexed_attachments
    with
    | Some (attachment_index, attachment) ->
        Hashtbl.replace used attachment_index ();
        Some attachment
    | None -> (
        match List.nth_opt indexed_attachments index with
        | Some (attachment_index, attachment)
          when not (Hashtbl.mem used attachment_index) ->
            Hashtbl.replace used attachment_index ();
            Some attachment
        | _ -> None)
  in
  let rec build index acc = function
    | [] -> Ok (List.rev acc)
    | (name, _) :: rest -> (
        match find_attachment index name with
        | None -> Error (Protocol ("message is missing attachment " ^ name))
        | Some attachment -> (
            match Discord.Attachment.id attachment with
            | None -> Error (Protocol "attachment response has no id")
            | Some attachment_id ->
                let location =
                  Location.encode
                    {
                      Location.channel_id;
                      message_id;
                      attachment_id;
                      filename = name;
                    }
                in
                build (index + 1) (location :: acc) rest))
  in
  match build 0 [] items with
  | Error error -> Error error
  | Ok locations ->
      let entries = file_entries_of_message message in
      Url_cache.put_message t.cache ~channel_id ~message_id entries;
      Ok locations

let rec upload_items ?channel_id:fixed_channel_id t runtime items =
  let check_quarantine () =
    List.find_map
      (fun (name, _) ->
        Option.map
          (fun reason -> (name, reason))
          (Url_cache.quarantined t.cache ~name))
      items
  in
  match check_quarantine () with
  | Some (name, reason) -> Error (Quarantined { name; reason })
  | None -> (
      let path_for channel_id = "/channels/" ^ channel_id ^ "/messages" in
      let select_upload_channel () =
        match (fixed_channel_id, t.resolve_channel) with
        | Some channel_id, _ -> Ok channel_id
        | None, Some resolve -> resolve ()
        | None, None ->
            Ok
              (Rate_scheduler.select_channel runtime.scheduler
                 ~meth:Discord.Rest.Post ~path_for)
      in
      let nonce = Discstore.Crypto.random_hex 12 in
      let split_and_upload () =
        let groups = split_items items in
        let rec loop acc = function
          | [] -> Ok (List.concat (List.rev acc))
          | group :: rest -> (
              match
                upload_items ?channel_id:fixed_channel_id t runtime group
              with
              | Ok locations -> loop (locations :: acc) rest
              | Error error -> Error error)
        in
        loop [] groups
      in
      let rec attempt ~channel_id ~attempts ~rate_attempts ~shrinks () =
        let uploads =
          List.map
            (fun (name, data) -> Discord.Attachment.Upload.create ~name data)
            items
        in
        let channel = Discord.Channel.create channel_id in
        let path = path_for channel_id in
        match
          call_once ~mark_unhealthy_on_auth:(fixed_channel_id = None) t runtime
            ~channel_id ~meth:Discord.Rest.Post ~path (fun () ->
              Discord.Message.send_files runtime.rest channel ~nonce uploads)
        with
        | Ok message -> (
            match locations_of_message t ~channel_id ~items message with
            | Ok locations -> Ok locations
            | Error error -> Error error)
        | Error (Rate_limited { retry_after; global; _ } as error) ->
            Rate_scheduler.record_rate_limit runtime.scheduler ~channel_id
              ~retry_after ~global;
            record_rate_limited ~global;
            if rate_attempts >= t.max_rate_attempts then Error error
            else begin
              runtime.sleep (max 0. retry_after +. jitter_amount t);
              match select_upload_channel () with
              | Error error -> Error error
              | Ok channel_id ->
                  attempt ~channel_id ~attempts
                    ~rate_attempts:(rate_attempts + 1) ~shrinks ()
            end
        | Error (Http_413 { status; code }) ->
            if List.length items > 1 then split_and_upload ()
            else
              let _, data = List.hd items in
              let old_max = t.max_file_bytes in
              let new_max =
                shrink_max_file_bytes t ~offending_size:(String.length data)
              in
              let error =
                Too_large { status; code; max_file_bytes = new_max }
              in
              if
                new_max < old_max
                && String.length data <= new_max
                && shrinks < 8
              then
                attempt ~channel_id ~attempts ~rate_attempts
                  ~shrinks:(shrinks + 1) ()
              else Error error
        | Error ((Timeout _ | Network _ | Server_error _) as error) ->
            if attempts < t.max_attempts then begin
              record_retry error;
              runtime.sleep (backoff_delay t attempts);
              attempt ~channel_id ~attempts:(attempts + 1) ~rate_attempts
                ~shrinks ()
            end
            else if List.length items > 1 then split_and_upload ()
            else Error error
        | Error ((NotFound _ | Http_4xx _) as error) ->
            let blob_implicated =
              match error with
              | Http_4xx { code = Some 50046 | Some 50110 | Some 50123; _ } ->
                  true
              | _ -> false
            in
            if blob_implicated then (
              let names = List.map fst items in
              let reason = error_to_string error in
              List.iter
                (fun name -> Url_cache.quarantine t.cache ~name ~reason)
                names;
              Error (Poisoned { names; reason }))
            else Error error
        | Error error -> Error error
      in
      match select_upload_channel () with
      | Error error -> Error error
      | Ok channel_id ->
          attempt ~channel_id ~attempts:1 ~rate_attempts:0 ~shrinks:0 ())

let put_result t ~name ~data =
  if name = "" || String.contains name '/' then
    Error (Protocol "invalid blob name")
  else if String.contains name '\r' || String.contains name '\n' then
    Error (Protocol "invalid blob name")
  else
    with_runtime t (fun runtime ->
        match Url_cache.quarantined t.cache ~name with
        | Some reason -> Error (Quarantined { name; reason })
        | None -> (
            match upload_items t runtime [ (name, data) ] with
            | Ok [ location ] -> Ok location
            | Ok _ ->
                Error (Protocol "single upload returned wrong location count")
            | Error error -> Error error))

let put t ~name ~data =
  match put_result t ~name ~data with
  | Ok location -> Ok location
  | Error error -> Error (error_to_string error)

let put_to_channel_result t ~channel_id ~name ~data =
  if name = "" || String.contains name '/' then
    Error (Protocol "invalid blob name")
  else if String.contains name '\r' || String.contains name '\n' then
    Error (Protocol "invalid blob name")
  else
    with_runtime t (fun runtime ->
        match upload_items ~channel_id t runtime [ (name, data) ] with
        | Ok [ location ] -> Ok location
        | Ok _ -> Error (Protocol "single upload returned wrong location count")
        | Error error -> Error error)

let create_batch t =
  { size_limit = t.batch_size; pending = []; completed = []; results = None }

let flush_pending t batch =
  match batch.pending with
  | [] -> Ok ()
  | items ->
      with_runtime t (fun runtime ->
          match upload_items t runtime items with
          | Ok locations ->
              batch.completed <- batch.completed @ locations;
              batch.pending <- [];
              Ok ()
          | Error error -> Error error)

let add_to_batch t batch ~name ~data =
  match batch.results with
  | Some _ -> Error (Protocol "batch has already been flushed")
  | None -> (
      if
        name = "" || String.contains name '/' || String.contains name '\r'
        || String.contains name '\n'
      then Error (Protocol "invalid blob name")
      else
        match Url_cache.quarantined t.cache ~name with
        | Some reason -> Error (Quarantined { name; reason })
        | None ->
            batch.pending <- batch.pending @ [ (name, data) ];
            if List.length batch.pending >= batch.size_limit then
              flush_pending t batch
            else Ok ())

let flush_batch t batch =
  match batch.results with
  | Some locations -> Ok locations
  | None -> (
      match flush_pending t batch with
      | Error error -> Error error
      | Ok () ->
          let locations = batch.completed in
          batch.results <- Some locations;
          Ok locations)

let put_batch_result t items =
  let batch = create_batch t in
  let rec add = function
    | [] -> flush_batch t batch
    | (name, data) :: rest -> (
        match add_to_batch t batch ~name ~data with
        | Ok () -> add rest
        | Error error -> Error error)
  in
  add items

let put_batch t items =
  match put_batch_result t items with
  | Ok locations -> Ok locations
  | Error error -> Error (error_to_string error)

let parse_timestamp = function
  | None -> None
  | Some value -> (
      let value = String.trim value in
      if String.length value < 19 then None
      else
        try
          let year = int_of_string (String.sub value 0 4) in
          let month = int_of_string (String.sub value 5 2) in
          let day = int_of_string (String.sub value 8 2) in
          let hour = int_of_string (String.sub value 11 2) in
          let minute = int_of_string (String.sub value 14 2) in
          let second = int_of_string (String.sub value 17 2) in
          let civil_days y m d =
            let y = if m <= 2 then y - 1 else y in
            let era = (if y >= 0 then y else y - 399) / 400 in
            let yoe = y - (era * 400) in
            let mp = m + if m > 2 then -3 else 9 in
            let doy = (((153 * mp) + 2) / 5) + d - 1 in
            let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
            (era * 146097) + doe - 719468
          in
          let days = civil_days year month day in
          Some
            (float_of_int
               ((days * 86400) + (hour * 3600) + (minute * 60) + second))
        with _ -> None)

let list_messages_result t ~channel_id ?before ?after ?(limit = 100) () =
  let path = "/channels/" ^ channel_id ^ "/messages" in
  with_runtime t (fun runtime ->
      match
        request_with_retry t runtime ~channel_id ~meth:Discord.Rest.Get ~path
          ~attempts:1 ~rate_attempts:0 (fun () ->
            Discord.Message.list runtime.rest ~channel_id ?before ?after ~limit
              ())
      with
      | Ok messages ->
          let converted =
            List.map
              (fun message ->
                let message_id = Discord.Message.id message in
                let entries = file_entries_of_message message in
                Url_cache.put_message t.cache ~channel_id ~message_id entries;
                let attachments =
                  Discord.Message.attachments message
                  |> List.filter_map (fun attachment ->
                      match Discord.Attachment.id attachment with
                      | None -> None
                      | Some attachment_id ->
                          Some
                            {
                              Discstore.Remote.attachment_id;
                              filename = Discord.Attachment.name attachment;
                              size = Discord.Attachment.size attachment;
                            })
                in
                {
                  Discstore.Remote.message_id;
                  channel_id;
                  timestamp =
                    parse_timestamp (Discord.Message.timestamp message);
                  attachments;
                })
              messages
          in
          Ok converted
      | Error error -> Error (error_to_string error))

let fetch_message t runtime ~channel_id ~message_id =
  let path = "/channels/" ^ channel_id ^ "/messages/" ^ message_id in
  match
    request_with_retry t runtime ~channel_id ~meth:Discord.Rest.Get ~path
      ~attempts:1 ~rate_attempts:0 (fun () ->
        Discord.Message.fetch runtime.rest ~channel_id ~message_id)
  with
  | Ok message -> Ok message
  | Error (NotFound _) ->
      Url_cache.delete_message t.cache ~channel_id ~message_id;
      Error (Message_deleted { channel_id; message_id })
  | Error error -> Error error

let refresh_message t runtime ~channel_id ~message_id =
  match fetch_message t runtime ~channel_id ~message_id with
  | Error error -> Error error
  | Ok message ->
      let entries = file_entries_of_message message in
      Url_cache.put_message t.cache ~channel_id ~message_id entries;
      Ok entries

let find_entry entries (location : Location.t) =
  match
    List.find_opt
      (fun (entry : Url_cache.attachment) ->
        entry.attachment_id = location.attachment_id)
      entries
  with
  | Some entry -> Some entry
  | None ->
      List.find_opt
        (fun (entry : Url_cache.attachment) ->
          entry.filename = location.filename)
        entries

let entry_needs_refresh t runtime (entry : Url_cache.entry) =
  match entry.expires_at with
  | None -> true
  | Some expires -> expires -. runtime.now () <= t.url_refresh_margin

let resolve_cached_url t runtime (location : Location.t) =
  match
    Url_cache.get t.cache ~channel_id:location.channel_id
      ~message_id:location.message_id ~attachment_id:location.attachment_id
  with
  | Some entry when not (entry_needs_refresh t runtime entry) -> Ok entry.url
  | _ -> (
      match
        refresh_message t runtime ~channel_id:location.channel_id
          ~message_id:location.message_id
      with
      | Error error -> Error error
      | Ok entries -> (
          match find_entry entries location with
          | Some entry -> Ok entry.Url_cache.url
          | None ->
              Error
                (Protocol
                   ("refreshed message has no attachment "
                  ^ location.attachment_id))))

let resolve_refreshed_url t runtime (location : Location.t) =
  match
    refresh_message t runtime ~channel_id:location.channel_id
      ~message_id:location.message_id
  with
  | Error error -> Error error
  | Ok entries -> (
      match find_entry entries location with
      | Some entry -> Ok entry.Url_cache.url
      | None ->
          Error
            (Protocol
               ("refreshed message has no attachment " ^ location.attachment_id))
      )

let get_result t ~location =
  match Location.parse location with
  | None -> Error (Invalid_location location)
  | Some parsed ->
      if Url_cache.is_deleted t.cache ~location then
        Error
          (Message_deleted
             {
               channel_id = parsed.Location.channel_id;
               message_id = parsed.message_id;
             })
      else
        with_runtime t (fun runtime ->
            let rec fetch ~force_refresh ~retried () =
              let url_result =
                if force_refresh then resolve_refreshed_url t runtime parsed
                else resolve_cached_url t runtime parsed
              in
              match url_result with
              | Error error -> Error error
              | Ok url -> (
                  match runtime.cdn.fetch url with
                  | Ok (200, body) -> Ok body
                  | Ok (((403 | 404) as status), _) ->
                      if retried then
                        Error
                          (Cdn_error
                             {
                               status = Some status;
                               message = "CDN rejected attachment after refresh";
                             })
                      else if force_refresh then
                        Error
                          (Cdn_error
                             {
                               status = Some status;
                               message = "CDN rejected refreshed attachment";
                             })
                      else fetch ~force_refresh:true ~retried:true ()
                  | Ok (status, _) ->
                      Error
                        (Cdn_error
                           {
                             status = Some status;
                             message = "CDN returned unexpected status";
                           })
                  | Error message ->
                      Error (Cdn_error { status = None; message }))
            in
            fetch ~force_refresh:false ~retried:false ())

let get t ~location =
  match get_result t ~location with
  | Ok data -> Ok data
  | Error error -> Error (error_to_string error)

let delete_result t ~location =
  match Location.parse location with
  | None -> Error (Invalid_location location)
  | Some parsed ->
      if Url_cache.is_deleted t.cache ~location then Ok ()
      else begin
        Url_cache.mark_deleted t.cache ~location
          ~channel_id:parsed.Location.channel_id ~message_id:parsed.message_id
          ~attachment_id:parsed.attachment_id;
        Ok ()
      end

let delete t ~location =
  match delete_result t ~location with
  | Ok () -> Ok ()
  | Error error -> Error (error_to_string error)

let delete_message_api t runtime ~channel_id ~message_id =
  let path = "/channels/" ^ channel_id ^ "/messages/" ^ message_id in
  match
    request_with_retry t runtime ~channel_id ~meth:Discord.Rest.Delete ~path
      ~attempts:1 ~rate_attempts:0 (fun () ->
        ignore (Discord.Rest.request runtime.rest Discord.Rest.Delete path))
  with
  | Ok () -> Ok ()
  | Error (NotFound _) -> Ok ()
  | Error error -> Error error

let bulk_delete_api t runtime ~channel_id message_ids =
  let path = "/channels/" ^ channel_id ^ "/messages/bulk-delete" in
  match
    request_with_retry t runtime ~channel_id ~meth:Discord.Rest.Post ~path
      ~attempts:1 ~rate_attempts:0 (fun () ->
        Discord.Message.bulk_delete runtime.rest ~channel_id message_ids)
  with
  | Ok () -> Ok ()
  | Error (NotFound _) ->
      List.fold_left
        (fun acc message_id ->
          match acc with
          | Error _ as error -> error
          | Ok () -> delete_message_api t runtime ~channel_id ~message_id)
        (Ok ()) message_ids
  | Error error -> Error error

let message_groups rows =
  let table = Hashtbl.create 16 in
  List.iter
    (fun (row : Url_cache.location_row) ->
      let location =
        Location.encode
          {
            Location.channel_id = row.channel_id;
            message_id = row.message_id;
            attachment_id = row.attachment_id;
            filename = row.filename;
          }
      in
      let key = (row.channel_id, row.message_id) in
      let previous = Option.value (Hashtbl.find_opt table key) ~default:[] in
      Hashtbl.replace table key (location :: previous))
    rows;
  Hashtbl.fold (fun key locations acc -> (key, locations) :: acc) table []

let purge_deleted t =
  with_runtime t (fun runtime ->
      let groups = message_groups (Url_cache.rows t.cache) in
      let eligible =
        List.filter_map
          (fun ((channel_id, message_id), locations) ->
            if
              locations <> []
              && List.for_all
                   (fun location -> Url_cache.is_deleted t.cache ~location)
                   locations
            then Some (channel_id, message_id)
            else None)
          groups
      in
      let by_channel = Hashtbl.create 4 in
      List.iter
        (fun (channel_id, message_id) ->
          let previous =
            Option.value (Hashtbl.find_opt by_channel channel_id) ~default:[]
          in
          Hashtbl.replace by_channel channel_id (message_id :: previous))
        eligible;
      let rec take count acc rest =
        match (count, rest) with
        | 0, _ | _, [] -> (List.rev acc, rest)
        | count, item :: rest -> take (count - 1) (item :: acc) rest
      in
      let total = ref 0 in
      let rec delete_channels = function
        | [] -> Ok !total
        | (channel_id, message_ids) :: rest -> (
            let rec batches = function
              | [] -> Ok ()
              | [ single ] -> (
                  match
                    delete_message_api t runtime ~channel_id ~message_id:single
                  with
                  | Ok () ->
                      Url_cache.delete_message t.cache ~channel_id
                        ~message_id:single;
                      Url_cache.clear_deleted t.cache ~channel_id
                        ~message_id:single;
                      incr total;
                      Ok ()
                  | Error error -> Error error)
              | ids -> (
                  let chunk, tail = take 100 [] ids in
                  match bulk_delete_api t runtime ~channel_id chunk with
                  | Ok () ->
                      List.iter
                        (fun message_id ->
                          Url_cache.delete_message t.cache ~channel_id
                            ~message_id;
                          Url_cache.clear_deleted t.cache ~channel_id
                            ~message_id;
                          incr total)
                        chunk;
                      batches tail
                  | Error error -> Error error)
            in
            match batches message_ids with
            | Error error -> Error error
            | Ok () -> delete_channels rest)
      in
      delete_channels
        (Hashtbl.fold (fun k v acc -> (k, v) :: acc) by_channel []))

let check_location_result t ~location =
  match Location.parse location with
  | None -> Error (error_to_string (Invalid_location location))
  | Some parsed ->
      with_runtime t (fun runtime ->
          match
            fetch_message t runtime ~channel_id:parsed.Location.channel_id
              ~message_id:parsed.message_id
          with
          | Error error -> Error (error_to_string error)
          | Ok message ->
              let entries = file_entries_of_message message in
              Url_cache.put_message t.cache
                ~channel_id:parsed.Location.channel_id
                ~message_id:parsed.message_id entries;
              let found =
                List.exists
                  (fun (entry : Url_cache.attachment) ->
                    entry.attachment_id = parsed.attachment_id
                    || entry.filename = parsed.filename)
                  entries
              in
              if found then Ok ()
              else Error "attachment is missing from message")

let delete_locations_result t ~locations =
  let rec mark = function
    | [] -> Ok ()
    | location :: rest -> (
        match delete_result t ~location with
        | Error error -> Error (error_to_string error)
        | Ok () -> mark rest)
  in
  match mark locations with
  | Error error -> Error error
  | Ok () -> (
      match purge_deleted t with
      | Ok count -> Ok count
      | Error error -> Error (error_to_string error))

let exists t ~location =
  match Location.parse location with
  | None -> false
  | Some parsed ->
      (not (Url_cache.is_deleted t.cache ~location))
      && Url_cache.has t.cache ~channel_id:parsed.Location.channel_id
           ~message_id:parsed.message_id ~attachment_id:parsed.attachment_id
           ~filename:parsed.filename

let list t =
  Url_cache.rows t.cache
  |> List.filter_map (fun (row : Url_cache.location_row) ->
      let location =
        Location.encode
          {
            Location.channel_id = row.channel_id;
            message_id = row.message_id;
            attachment_id = row.attachment_id;
            filename = row.filename;
          }
      in
      if Url_cache.is_deleted t.cache ~location then None
      else Some (location, row.filename))

let put_result_for_blob_store = put_result
let get_result_for_blob_store = get_result
let delete_result_for_blob_store = delete_result

let parse_adapter_spec spec =
  let read_string name fields =
    match List.assoc_opt name fields with
    | Some (`String value) -> Some value
    | _ -> None
  in
  let read_int name fields =
    match List.assoc_opt name fields with
    | Some (`Int value) -> Some value
    | _ -> None
  in
  let trimmed = String.trim spec in
  if trimmed <> "" && trimmed.[0] = '{' then
    let fields =
      match Yojson.Safe.from_string trimmed with
      | `Assoc fields -> fields
      | _ -> invalid_arg "discord config must be a JSON object"
    in
    let channel_id =
      match read_string "channel_id" fields with
      | Some value when value <> "" -> value
      | _ -> invalid_arg "discord config requires channel_id"
    in
    let token =
      match read_string "token" fields with
      | Some value -> strip_token (Some value)
      | None -> strip_token (Sys.getenv_opt "DISCORD_TOKEN")
    in
    let token =
      match token with
      | Some token -> token
      | None -> invalid_arg "discord config requires token or DISCORD_TOKEN"
    in
    let endpoint = read_string "endpoint" fields in
    let max_file_bytes = read_int "max_file_bytes" fields in
    (channel_id, token, endpoint, max_file_bytes)
  else
    let channel_id = trimmed in
    if channel_id = "" then invalid_arg "discord config requires channel_id";
    let token =
      match strip_token (Sys.getenv_opt "DISCORD_TOKEN") with
      | Some token -> token
      | None -> invalid_arg "DISCORD_TOKEN is not set"
    in
    (channel_id, token, None, None)

module Blob_store : Discstore.Blob_store.S with type t = t = struct
  type nonrec t = t

  let create spec =
    let channel_id, token, endpoint, max_file_bytes = parse_adapter_spec spec in
    make_base ~channel_id ?endpoint ?max_file_bytes ~lazy_token:token ()

  let put t ~name ~data =
    match put_result_for_blob_store t ~name ~data with
    | Ok location -> Ok location
    | Error error -> Error (error_to_string error)

  let get t ~location =
    match get_result_for_blob_store t ~location with
    | Ok data -> Ok data
    | Error error -> Error (error_to_string error)

  let delete t ~location =
    match delete_result_for_blob_store t ~location with
    | Ok () -> Ok ()
    | Error error -> Error (error_to_string error)

  let exists = exists
  let list = list
end
