open Discstore
module Discord_store = Store.Make (Discord_backend.Blob_store)

module Discord_store_backend = struct
  include Discord_store

  let clear_quarantine ?name t =
    Discord_backend.clear_quarantine ?name (Discord_store.backend t)
end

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
    | _ -> raise (Config.Error "discord backend requires an Eio runtime")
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
    let to_remote_location (loc : Location.t) : Remote.location =
      {
        Remote.channel_id = loc.Location.channel_id;
        message_id = loc.message_id;
        attachment_id = loc.attachment_id;
        filename = loc.filename;
      }
    in
    let encode_location (loc : Remote.location) =
      Location.encode
        {
          Location.channel_id = loc.Remote.channel_id;
          message_id = loc.message_id;
          attachment_id = loc.attachment_id;
          filename = loc.filename;
        }
    in
    let remote : Remote.ops =
      {
        list_messages =
          (fun ~channel_id ~before ~after ~limit ->
            Discord_backend.list_messages_result discord ~channel_id ?before
              ?after ~limit ());
        describe_location =
          (fun value ->
            match Location.parse value with
            | None -> None
            | Some loc -> Some (to_remote_location loc));
        encode_location;
        check_location =
          (fun loc ->
            Discord_backend.check_location_result discord
              ~location:(encode_location loc));
        delete_locations =
          (fun locations ->
            let encoded = List.map encode_location locations in
            Discord_backend.delete_locations_result discord ~locations:encoded);
      }
    in
    let replica =
      if not config.replication_enabled then None
      else
        Some
          {
            Store.replica_channels = Config.replica_channels config;
            replica_guild_id = Config.replica_guild_id config;
            replica_put =
              (fun ~channel_id ~name ~data ->
                match
                  Discord_backend.put_to_channel_result discord ~channel_id
                    ~name ~data
                with
                | Ok location -> Ok location
                | Error error -> Error (Discord_backend.error_to_string error));
          }
    in
    let store = Discord_store.create_with ~remote ?replica config discord in
    Backend.pack
      ~on_close:(fun () -> Catalog.close adapter_catalog)
      (module Discord_store_backend : Backend.S with type t = Discord_store.t)
      store
  with exn ->
    Catalog.close adapter_catalog;
    raise exn

let create ?sw ?net ?clock (config : Config.t) =
  match config.Config.backend with
  | "local" when config.Config.replication_enabled ->
      raise (Config.Error "replication_enabled requires the discord backend")
  | "local" -> Backend.create_local config
  | "discord" -> create_discord ?sw ?net ?clock config
  | backend ->
      raise
        (Config.Error
           ("unknown backend: " ^ backend ^ " (expected local or discord)"))
