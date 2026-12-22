open Discstore
open Discstore_web

let usage () =
  prerr_endline
    "usage: discstore_web [--config FILE] [serve | admin create <username>]";
  exit 2

let split_config args =
  let rec loop config acc = function
    | "--config" :: path :: rest -> loop (Some path) acc rest
    | arg :: rest when String.length arg > 9 && String.sub arg 0 9 = "--config="
      ->
        loop (Some (String.sub arg 9 (String.length arg - 9))) acc rest
    | arg :: rest -> loop config (arg :: acc) rest
    | [] -> (config, List.rev acc)
  in
  loop None [] args

let config_path explicit =
  match explicit with
  | Some path -> path
  | None -> (
      match Sys.getenv_opt "DISCSTORE_CONFIG" with
      | Some path -> path
      | None -> "discstore.json")

exception Shutdown

let is_cancelled = function Eio.Cancel.Cancelled _ -> true | _ -> false

(* Sleeps until the next task is due (clamped to 1s..5min), then runs every due
   task; returns immediately when all intervals are 0. *)
let maintenance_loop ~clock config backend =
  let rec loop () =
    let state = Maintenance.load_state config in
    match Maintenance.next_due config state ~now:(Eio.Time.now clock) with
    | None -> ()
    | Some wait ->
        Eio.Time.sleep clock (Float.min 300.0 (Float.max 1.0 wait));
        (try
           ignore
             (Maintenance.run ~is_fatal:is_cancelled ~now:(Eio.Time.now clock)
                config backend)
         with exn when not (is_cancelled exn) ->
           Log.error "maintenance_error"
             [ ("error", `String (Printexc.to_string exn)) ]);
        loop ()
  in
  loop ()

let serve config =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let api = Api.create ~sw ~net ~clock config in
  Fun.protect
    ~finally:(fun () -> Api.close api)
    (fun () ->
      let stopped = ref false in
      let shutdown = Eio.Condition.create () in
      let handle_signal (_ : int) =
        stopped := true;
        Eio.Condition.broadcast shutdown
      in
      let old_int = Sys.signal Sys.sigint (Signal_handle handle_signal) in
      let old_term = Sys.signal Sys.sigterm (Signal_handle handle_signal) in
      Fun.protect
        ~finally:(fun () ->
          Sys.set_signal Sys.sigint old_int;
          Sys.set_signal Sys.sigterm old_term)
        (fun () ->
          try
            Eio.Switch.run @@ fun server_sw ->
            Log.info "server_start"
              [
                ("address", `String config.Config.listen_address);
                ("port", `Int config.listen_port);
                ("backend", `String config.backend);
                ( "maintenance_scrub_interval",
                  `Float config.maintenance_scrub_interval );
                ( "maintenance_gc_interval",
                  `Float config.maintenance_gc_interval );
                ( "maintenance_thumbs_interval",
                  `Float config.maintenance_thumbs_interval );
              ];
            Eio.Fiber.fork ~sw:server_sw (fun () ->
                maintenance_loop ~clock config (Api.backend api));
            Eio.Fiber.fork ~sw:server_sw (fun () ->
                Eio.Condition.loop_no_mutex shutdown (fun () ->
                    if !stopped then Some () else None);
                Eio.Switch.fail server_sw Shutdown);
            Api.run
              ~on_error:(fun exn ->
                Log.error "connection_error"
                  [ ("error", `String (Printexc.to_string exn)) ])
              ~sw:server_sw ~net api
          with Shutdown -> ()))

let admin_create config username =
  let password =
    match Sys.getenv_opt Config.admin_password_env with
    | Some password when String.trim password <> "" -> password
    | _ ->
        raise
          (Config.Error
             ("environment variable " ^ Config.admin_password_env
            ^ " is required"))
  in
  if String.trim username = "" then raise (Config.Error "username is required");
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let api = Api.create ~sw ~net ~clock config in
  Fun.protect
    ~finally:(fun () -> Api.close api)
    (fun () ->
      let catalog = Api.catalog api in
      if Catalog.get_user_by_username catalog username <> None then
        raise (Catalog.Error ("user already exists: " ^ username));
      let user =
        Accounts.create_user catalog ~username ~password ~role:"admin"
      in
      print_endline user.id)

let () =
  try
    let explicit_config, args =
      split_config (Array.to_list Sys.argv |> List.tl)
    in
    match args with
    | [] | [ "serve" ] ->
        let config = Config.load (config_path explicit_config) in
        serve config
    | [ "admin"; "create"; username ] ->
        let config = Config.load (config_path explicit_config) in
        admin_create config username
    | _ -> usage ()
  with
  | Config.Error msg | Store.Error msg | Catalog.Error msg | Sys_error msg ->
    prerr_endline ("error: " ^ msg);
    exit 1
