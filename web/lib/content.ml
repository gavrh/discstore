open Discstore
open Accounts

let error_reply status message : Web_response.reply =
  {
    status;
    headers = [ ("Content-Type", "application/json") ];
    body = Yojson.Basic.to_string (`Assoc [ ("error", `String message) ]);
    stream = None;
  }

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let safe_filename name =
  let buffer = Buffer.create (String.length name) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code >= 32 && c <> '"' && c <> '\\' then Buffer.add_char buffer c)
    name;
  let value = Buffer.contents buffer in
  if value = "" then "download" else value

let query_param resource name =
  match String.index_opt resource '?' with
  | None -> None
  | Some i ->
      let query =
        String.sub resource (i + 1) (String.length resource - i - 1)
      in
      String.split_on_char '&' query
      |> List.find_map (fun pair ->
             match String.index_opt pair '=' with
             | Some j
               when String.sub pair 0 j = name ->
                 Some
                   (String.sub pair (j + 1) (String.length pair - j - 1))
             | None when pair = name -> Some ""
             | _ -> None)

type range = Ignore | Satisfiable of int * int | Unsatisfiable

let parse_nonneg s =
  if s = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') s) then
    None
  else
    match int_of_string_opt s with
    | Some n -> Some n
    | None -> Some max_int

let parse_range header total =
  let value = String.trim header in
  if not (starts_with ~prefix:"bytes=" (String.lowercase_ascii value)) then
    Ignore
  else
    let spec = String.trim (String.sub value 6 (String.length value - 6)) in
    if String.contains spec ',' then Ignore
    else
      match String.index_opt spec '-' with
      | None -> Ignore
      | Some i ->
          let left = String.trim (String.sub spec 0 i) in
          let right =
            String.trim (String.sub spec (i + 1) (String.length spec - i - 1))
          in
          if left = "" then
            match parse_nonneg right with
            | None -> Ignore
            | Some 0 -> Unsatisfiable
            | Some suffix ->
                if total = 0 then Unsatisfiable
                else
                  let start = max 0 (total - suffix) in
                  Satisfiable (start, total - 1)
          else
            match parse_nonneg left with
            | None -> Ignore
            | Some start ->
                if total = 0 || start >= total then Unsatisfiable
                else if right = "" then Satisfiable (start, total - 1)
                else
                  match parse_nonneg right with
                  | None -> Ignore
                  | Some last ->
                      if last < start then Unsatisfiable
                      else Satisfiable (start, min last (total - 1))

module Slice_source = struct
  type t = {
    mutable slices : string Seq.t;
    mutable current : string;
    mutable position : int;
    mutable exhausted : bool;
  }

  let read_methods = []

  let single_read t dst =
    if Cstruct.length dst = 0 then invalid_arg "empty read buffer";
    let rec pull () =
      if t.position < String.length t.current then begin
        let available = String.length t.current - t.position in
        let count = min available (Cstruct.length dst) in
        Cstruct.blit_from_string t.current t.position dst 0 count;
        t.position <- t.position + count;
        count
      end
      else if t.exhausted then raise End_of_file
      else
        match Seq.uncons t.slices with
        | None ->
            t.exhausted <- true;
            raise End_of_file
        | Some (slice, rest) ->
            t.slices <- rest;
            t.current <- slice;
            t.position <- 0;
            pull ()
    in
    pull ()
end

let flow_of_seq seq =
  let state =
    Slice_source.
      { slices = seq; current = ""; position = 0; exhausted = false }
  in
  Eio.Resource.T (state, Eio.Flow.Pi.source (module Slice_source))

let download backend (principal : principal) request id : Web_response.reply =
  let catalog = Backend.catalog backend in
  match Catalog.get_object catalog id with
  | None -> error_reply `Not_found "object not found"
  | Some obj
    when principal.user.role <> "admin" && obj.owner <> principal.user.id ->
      error_reply `Forbidden "forbidden"
  | Some obj ->
      let headers = Http.Request.headers request in
      let is_head = Http.Request.meth request = `HEAD in
      let inline =
        match query_param (Http.Request.resource request) "inline" with
        | Some ("1" | "true" | "yes") -> true
        | _ -> false
      in
      let content_type =
        if inline then Media.content_type_of_name obj.name
        else "application/octet-stream"
      in
      let disposition = if inline then "inline" else "attachment" in
      let common_headers =
        [
          ("Accept-Ranges", "bytes");
          ("Content-Type", content_type);
          ( "Content-Disposition",
            Printf.sprintf "%s; filename=\"%s\"" disposition
              (safe_filename obj.name) );
          ("X-Content-Type-Options", "nosniff");
        ]
        @
        if inline then
          [ ("Content-Security-Policy", "default-src 'none'; sandbox") ]
        else []
      in
      let total = obj.size in
      let range =
        match Http.Header.get headers "range" with
        | None -> Ignore
        | Some value -> parse_range value total
      in
      match range with
      | Unsatisfiable ->
          {
            status = `Requested_range_not_satisfiable;
            headers =
              [
                ("Accept-Ranges", "bytes");
                ("Content-Range", Printf.sprintf "bytes */%d" total);
                ("Content-Length", "0");
              ];
            body = "";
            stream = None;
          }
      | Satisfiable (start, last) ->
          let length = last - start + 1 in
          let headers =
            common_headers
            @ [
                ("Content-Range", Printf.sprintf "bytes %d-%d/%d" start last total);
                ("Content-Length", string_of_int length);
              ]
          in
          let stream =
            if is_head then None
            else
              Some
                (flow_of_seq
                   (Backend.range_slices backend id ~offset:start ~length))
          in
          {
            status = `Partial_content;
            headers;
            body = "";
            stream;
          }
      | Ignore ->
          let headers =
            common_headers @ [ ("Content-Length", string_of_int total) ]
          in
          let stream =
            if is_head then None
            else
              Some
                (flow_of_seq
                   (Backend.range_slices backend id ~offset:0 ~length:total))
          in
          { status = `OK; headers; body = ""; stream }
