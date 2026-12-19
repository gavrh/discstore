open Discstore
open Discstore_web

let usage () =
  prerr_endline
    "usage: discstore_web [--config FILE] [serve | admin create <username>]";
  exit 2

let split_config args =
  let rec loop config acc = function
    | "--config" :: path :: rest -> loop (Some path) acc rest
    | arg :: rest when String.length arg > 9 && String.sub arg 0 9 = "--config=" ->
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

let handle_signal shutdown (_ : int) =
  Eio.Condition.broadcast shutdown

let serve config =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let api = Api.create ~sw ~net ~clock config in
  Fun.protect
    ~finally:(fun () -> Api.close api)
    (fun () ->
      let stop, stop_resolver = Eio.Promise.create () in
      let shutdown = Eio.Condition.create () in
      Eio.Fiber.fork ~sw (fun () ->
          Eio.Condition.await_no_mutex shutdown;
          ignore (Eio.Promise.try_resolve stop_resolver ()));
      Sys.set_signal Sys.sigint (Signal_handle (handle_signal shutdown));
      Sys.set_signal Sys.sigterm (Signal_handle (handle_signal shutdown));
      Api.run ~stop
        ~on_error:(fun exn ->
          Printf.eprintf "connection error: %s\n%!"
            (Printexc.to_string exn))
        ~sw ~net api)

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
    let explicit_config, args = split_config (Array.to_list Sys.argv |> List.tl) in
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
