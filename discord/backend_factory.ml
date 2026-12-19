open Discstore

module Discord_store = Store.Make (Discord_backend.Blob_store)

let token_from_env () =
  match Sys.getenv_opt "DISCORD_TOKEN" with
  | Some token when String.trim token <> "" -> String.trim token
  | _ ->
      raise
        (Config.Error
           "environment variable DISCORD_TOKEN is required when backend is \
            discord")

let create_discord ?sw ?net ?clock (config : Config.t) =
  let token = token_from_env () in
  let sw, net, clock =
    match (sw, net, clock) with
    | Some sw, Some net, Some clock -> (sw, net, clock)
    | _ ->
        raise
          (Config.Error "discord backend requires an Eio runtime")
  in
  Store.mkdir_p (Filename.dirname config.catalog_path);
  let adapter_catalog = Catalog.open_ config.catalog_path in
  try
    let initial_volume_id =
      Option.map
        (fun (volume : Catalog.volume) -> volume.id)
        (Catalog.pick_volume adapter_catalog)
    in
    let resolve_channel () =
      match Catalog.pick_volume adapter_catalog with
      | Some volume when volume.channel_id = "" ->
          Error
            (Discord_backend.Protocol
               ("volume " ^ volume.id ^ " has no channel_id"))
      | Some volume -> Ok volume.channel_id
      | None ->
          Error
            (Discord_backend.Protocol
               "no volume configured; run 'volume add' first")
    in
    let discord =
      Discord_backend.create ?endpoint:config.discord_endpoint
        ~timeout:config.discord_timeout ~batch_size:config.discord_batch_size
        ~url_refresh_margin:config.discord_url_refresh_margin
        ~catalog:adapter_catalog ?volume_id:initial_volume_id ~resolve_channel
        ~sw ~net ~clock ~token ()
    in
    let store = Discord_store.create_with config discord in
    Backend.pack ~on_close:(fun () -> Catalog.close adapter_catalog)
      (module Discord_store : Backend.S with type t = Discord_store.t)
      store
  with exn ->
    Catalog.close adapter_catalog;
    raise exn

let create ?sw ?net ?clock (config : Config.t) =
  match config.Config.backend with
  | "local" -> Backend.create_local config
  | "discord" -> create_discord ?sw ?net ?clock config
  | backend ->
      raise
        (Config.Error
           ("unknown backend: " ^ backend ^ " (expected local or discord)"))
