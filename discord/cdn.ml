type t = { fetch : string -> (int * string, string) result }

let https_factory () =
  let config =
    lazy
      (let authenticator =
         match Ca_certs.authenticator () with
         | Ok authenticator -> authenticator
         | Error (`Msg message) -> failwith ("cdn: ca-certs: " ^ message)
       in
       match Tls.Config.client ~authenticator () with
       | Ok config -> config
       | Error (`Msg message) -> failwith ("cdn: tls config: " ^ message))
  in
  fun uri raw ->
    let host =
      Uri.host uri
      |> Option.map (fun name -> Domain_name.(host_exn (of_string_exn name)))
    in
    Tls_eio.client_of_flow ?host (Lazy.force config) raw

let max_body = 64 * 1024 * 1024

let create ~sw ~net ~clock ~timeout () =
  let client = Cohttp_eio.Client.make ~https:(Some (https_factory ())) net in
  let fetch url =
    try
      Eio.Time.with_timeout_exn clock timeout (fun () ->
          let uri = Uri.of_string url in
          let response, body = Cohttp_eio.Client.get client ~sw uri in
          let status = Http.Status.to_int (Http.Response.status response) in
          let body =
            Eio.Buf_read.parse_exn ~max_size:max_body Eio.Buf_read.take_all body
          in
          Ok (status, body))
    with
    | Eio.Time.Timeout -> Error "cdn request timed out"
    | Failure message -> Error ("cdn request failed: " ^ message)
    | exn -> Error ("cdn request failed: " ^ Printexc.to_string exn)
  in
  { fetch }
