open Discstore

let session_cookie_name = "discstore_session"
let session_token_prefix = "dss_"
let api_key_prefix = "dsk_"

type principal = { user : Catalog.user; via : [ `Session | `Api_key ] }

let hash_token token = Crypto.blake2b_256 token
let random_token prefix = prefix ^ Crypto.random_hex 32

let create_session catalog ~config (user : Catalog.user) =
  let now = Catalog.now () in
  let token = random_token session_token_prefix in
  let session : Catalog.session =
    {
      token_hash = hash_token token;
      user_id = user.id;
      created_at = now;
      expires_at = now +. config.Config.session_ttl_seconds;
    }
  in
  Catalog.delete_expired_sessions catalog ~now;
  Catalog.insert_session catalog session;
  (token, session)

let login catalog ~config ~username ~password =
  match Catalog.get_user_by_username catalog username with
  | None -> None
  | Some user ->
      if not (Password.verify ~hash:user.password_hash password) then None
      else begin
        let user =
          if Password.needs_rehash user.password_hash then begin
            let password_hash = Password.hash password in
            Catalog.update_user_password catalog ~id:user.id ~password_hash;
            { user with password_hash }
          end
          else user
        in
        let token, session = create_session catalog ~config user in
        Some (token, session, user)
      end

let bearer_token headers =
  match Http.Header.get headers "authorization" with
  | None -> None
  | Some value ->
      let value = String.trim value in
      let lower = String.lowercase_ascii value in
      if String.length lower > 7 && String.sub lower 0 7 = "bearer " then
        let token = String.trim (String.sub value 7 (String.length value - 7)) in
        if token = "" then None else Some token
      else None

let cookie_token headers =
  Http.Header.get_multi headers "cookie"
  |> List.find_map (fun header ->
         String.split_on_char ';' header
         |> List.find_map (fun part ->
                match String.split_on_char '=' (String.trim part) with
                | name :: rest
                  when String.trim name = session_cookie_name ->
                    let value = String.concat "=" rest |> String.trim in
                    if value = "" then None else Some value
                | _ -> None))

let request_token headers =
  match bearer_token headers with
  | Some token -> Some token
  | None -> cookie_token headers

let resolve_token catalog ~now token =
  let token_hash = hash_token token in
  match Catalog.get_session catalog token_hash with
  | Some session ->
      if session.expires_at <= now then None
      else
        Option.map
          (fun user -> { user; via = `Session })
          (Catalog.get_user catalog session.user_id)
  | None -> (
      match Catalog.get_api_key_by_hash catalog token_hash with
      | Some key when not key.revoked ->
          Option.map
            (fun user -> { user; via = `Api_key })
            (Catalog.get_user catalog key.user_id)
      | _ -> None)

let authenticate catalog headers =
  match request_token headers with
  | None -> None
  | Some token -> resolve_token catalog ~now:(Catalog.now ()) token

let logout catalog headers =
  match request_token headers with
  | None -> ()
  | Some token -> Catalog.delete_session catalog (hash_token token)

let create_session_cookie ~config ~max_age token =
  let attributes =
    [
      session_cookie_name ^ "=" ^ token;
      "HttpOnly";
      "SameSite=Lax";
      "Path=/";
      "Max-Age=" ^ string_of_int max_age;
    ]
    @ if config.Config.cookie_secure then [ "Secure" ] else []
  in
  String.concat "; " attributes

let clear_session_cookie ~config =
  let attributes =
    [
      session_cookie_name ^ "=";
      "HttpOnly";
      "SameSite=Lax";
      "Path=/";
      "Max-Age=0";
    ]
    @ if config.Config.cookie_secure then [ "Secure" ] else []
  in
  String.concat "; " attributes

let create_user catalog ~username ~password ~role =
  let id = "usr-" ^ Crypto.random_id () in
  let password_hash = Password.hash password in
  Catalog.add_user catalog ~id ~username ~password_hash ~role

let create_api_key catalog ~user_id ~label =
  let raw = random_token api_key_prefix in
  let id = "key-" ^ Crypto.random_id () in
  let key =
    Catalog.add_api_key catalog ~id ~key_hash:(hash_token raw) ~label ~user_id
  in
  (raw, key)

let revoke_api_key catalog id =
  Catalog.revoke_api_key catalog ~id ~revoked_at:(Catalog.now ())

let bootstrap_admin catalog config =
  match config.Config.bootstrap_admin with
  | None -> ()
  | Some username -> (
      match Catalog.get_user_by_username catalog username with
      | Some _ -> ()
      | None -> (
          match Sys.getenv_opt Config.admin_password_env with
          | Some password when String.trim password <> "" ->
              ignore
                (create_user catalog ~username ~password ~role:"admin")
          | _ ->
              raise
                (Config.Error
                   ("environment variable " ^ Config.admin_password_env
                  ^ " is required to bootstrap admin " ^ username))))
