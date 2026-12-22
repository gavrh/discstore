type entry = { url : string; expires_at : float option; fetched_at : float }

type attachment = {
  attachment_id : string;
  filename : string;
  url : string;
  expires_at : float option;
}

type location_row = {
  channel_id : string;
  message_id : string;
  attachment_id : string;
  filename : string;
}

type t = {
  catalog : Discstore.Catalog.t option;
  urls : (string * string * string, entry * string) Hashtbl.t;
  deleted : (string, unit) Hashtbl.t;
  quarantined : (string, string) Hashtbl.t;
}

let schema =
  {|
CREATE TABLE IF NOT EXISTS discord_url_cache (
  channel_id TEXT NOT NULL,
  message_id TEXT NOT NULL,
  attachment_id TEXT NOT NULL,
  filename TEXT NOT NULL,
  url TEXT NOT NULL,
  expires_at REAL,
  fetched_at REAL NOT NULL,
  PRIMARY KEY (channel_id, message_id, attachment_id)
);
CREATE INDEX IF NOT EXISTS discord_url_cache_message_idx
  ON discord_url_cache(channel_id, message_id);
CREATE TABLE IF NOT EXISTS discord_deleted_locations (
  location TEXT PRIMARY KEY,
  channel_id TEXT NOT NULL,
  message_id TEXT NOT NULL,
  attachment_id TEXT NOT NULL,
  deleted_at REAL NOT NULL
);
CREATE TABLE IF NOT EXISTS discord_quarantine (
  blob_name TEXT PRIMARY KEY,
  reason TEXT NOT NULL,
  created_at REAL NOT NULL
);
|}

let create catalog =
  Option.iter
    (fun (catalog : Discstore.Catalog.t) ->
      Discstore.Catalog.exec_sql catalog schema)
    catalog;
  {
    catalog;
    urls = Hashtbl.create 64;
    deleted = Hashtbl.create 64;
    quarantined = Hashtbl.create 16;
  }

let opt_float_column row index =
  match row.(index) with
  | Sqlite3.Data.NULL | Sqlite3.Data.NONE -> None
  | Sqlite3.Data.FLOAT value -> Some value
  | Sqlite3.Data.INT value -> Some (Int64.to_float value)
  | Sqlite3.Data.TEXT value -> float_of_string_opt value
  | _ -> None

let put_message t ~channel_id ~message_id attachments =
  let fetched_at = Unix.gettimeofday () in
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.with_tx catalog (fun () ->
          Discstore.Catalog.execute catalog
            "DELETE FROM discord_url_cache WHERE channel_id = ? AND message_id \
             = ?"
            [
              Discstore.Catalog.d_text channel_id;
              Discstore.Catalog.d_text message_id;
            ];
          List.iter
            (fun (attachment : attachment) ->
              Discstore.Catalog.execute catalog
                "INSERT INTO discord_url_cache (channel_id, message_id, \
                 attachment_id, filename, url, expires_at, fetched_at) VALUES \
                 (?, ?, ?, ?, ?, ?, ?)"
                [
                  Discstore.Catalog.d_text channel_id;
                  Discstore.Catalog.d_text message_id;
                  Discstore.Catalog.d_text attachment.attachment_id;
                  Discstore.Catalog.d_text attachment.filename;
                  Discstore.Catalog.d_text attachment.url;
                  (match attachment.expires_at with
                  | None -> Sqlite3.Data.NULL
                  | Some value -> Discstore.Catalog.d_float value);
                  Discstore.Catalog.d_float fetched_at;
                ])
            attachments)
  | None ->
      let stale = ref [] in
      Hashtbl.iter
        (fun ((channel, message, _) as key) _ ->
          if channel = channel_id && message = message_id then
            stale := key :: !stale)
        t.urls;
      List.iter (Hashtbl.remove t.urls) !stale;
      List.iter
        (fun (attachment : attachment) ->
          Hashtbl.replace t.urls
            (channel_id, message_id, attachment.attachment_id)
            ( {
                url = attachment.url;
                expires_at = attachment.expires_at;
                fetched_at;
              },
              attachment.filename ))
        attachments

let get t ~channel_id ~message_id ~attachment_id =
  match t.catalog with
  | Some catalog -> (
      match
        Discstore.Catalog.query catalog
          "SELECT url, expires_at, fetched_at FROM discord_url_cache WHERE \
           channel_id = ? AND message_id = ? AND attachment_id = ?"
          [
            Discstore.Catalog.d_text channel_id;
            Discstore.Catalog.d_text message_id;
            Discstore.Catalog.d_text attachment_id;
          ]
      with
      | [] -> None
      | row :: _ ->
          Some
            {
              url = Discstore.Catalog.req_text row 0;
              expires_at = opt_float_column row 1;
              fetched_at = Discstore.Catalog.req_float row 2;
            })
  | None ->
      Option.map fst
        (Hashtbl.find_opt t.urls (channel_id, message_id, attachment_id))

let has t ~channel_id ~message_id ~attachment_id ~filename =
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.query catalog
        "SELECT 1 FROM discord_url_cache WHERE channel_id = ? AND message_id = \
         ? AND attachment_id = ? AND filename = ?"
        [
          Discstore.Catalog.d_text channel_id;
          Discstore.Catalog.d_text message_id;
          Discstore.Catalog.d_text attachment_id;
          Discstore.Catalog.d_text filename;
        ]
      <> []
  | None -> (
      match Hashtbl.find_opt t.urls (channel_id, message_id, attachment_id) with
      | Some (_, cached_filename) -> cached_filename = filename
      | None -> false)

let delete_message t ~channel_id ~message_id =
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.execute catalog
        "DELETE FROM discord_url_cache WHERE channel_id = ? AND message_id = ?"
        [
          Discstore.Catalog.d_text channel_id;
          Discstore.Catalog.d_text message_id;
        ]
  | None ->
      let stale = ref [] in
      Hashtbl.iter
        (fun ((channel, message, _) as key) _ ->
          if channel = channel_id && message = message_id then
            stale := key :: !stale)
        t.urls;
      List.iter (Hashtbl.remove t.urls) !stale

let rows t : location_row list =
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.query catalog
        "SELECT channel_id, message_id, attachment_id, filename FROM \
         discord_url_cache ORDER BY channel_id, message_id, attachment_id"
        []
      |> List.map (fun row ->
          {
            channel_id = Discstore.Catalog.req_text row 0;
            message_id = Discstore.Catalog.req_text row 1;
            attachment_id = Discstore.Catalog.req_text row 2;
            filename = Discstore.Catalog.req_text row 3;
          })
  | None ->
      Hashtbl.fold
        (fun (channel_id, message_id, attachment_id) (_, filename) acc ->
          { channel_id; message_id; attachment_id; filename } :: acc)
        t.urls []
      |> List.sort (fun a b ->
          let compare_string = String.compare in
          let c = compare_string a.channel_id b.channel_id in
          if c <> 0 then c
          else
            let c = compare_string a.message_id b.message_id in
            if c <> 0 then c else compare_string a.attachment_id b.attachment_id)

let mark_deleted t ~location ~channel_id ~message_id ~attachment_id =
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.execute catalog
        "INSERT OR REPLACE INTO discord_deleted_locations (location, \
         channel_id, message_id, attachment_id, deleted_at) VALUES (?, ?, ?, \
         ?, ?)"
        [
          Discstore.Catalog.d_text location;
          Discstore.Catalog.d_text channel_id;
          Discstore.Catalog.d_text message_id;
          Discstore.Catalog.d_text attachment_id;
          Discstore.Catalog.d_float (Unix.gettimeofday ());
        ]
  | None -> Hashtbl.replace t.deleted location ()

let is_deleted t ~location =
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.query catalog
        "SELECT 1 FROM discord_deleted_locations WHERE location = ?"
        [ Discstore.Catalog.d_text location ]
      <> []
  | None -> Hashtbl.mem t.deleted location

let clear_deleted t ~channel_id ~message_id =
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.execute catalog
        "DELETE FROM discord_deleted_locations WHERE channel_id = ? AND \
         message_id = ?"
        [
          Discstore.Catalog.d_text channel_id;
          Discstore.Catalog.d_text message_id;
        ]
  | None ->
      Hashtbl.filter_map_inplace
        (fun location () ->
          let parsed = Location.parse location in
          match parsed with
          | Some loc
            when loc.channel_id = channel_id && loc.message_id = message_id ->
              None
          | _ -> Some ())
        t.deleted

let quarantine t ~name ~reason =
  match t.catalog with
  | Some catalog ->
      Discstore.Catalog.execute catalog
        "INSERT OR REPLACE INTO discord_quarantine (blob_name, reason, \
         created_at) VALUES (?, ?, ?)"
        [
          Discstore.Catalog.d_text name;
          Discstore.Catalog.d_text reason;
          Discstore.Catalog.d_float (Unix.gettimeofday ());
        ]
  | None -> Hashtbl.replace t.quarantined name reason

let quarantined t ~name =
  match t.catalog with
  | Some catalog -> (
      match
        Discstore.Catalog.query catalog
          "SELECT reason FROM discord_quarantine WHERE blob_name = ?"
          [ Discstore.Catalog.d_text name ]
      with
      | [] -> None
      | row :: _ -> Some (Discstore.Catalog.req_text row 0))
  | None -> Hashtbl.find_opt t.quarantined name

let clear_quarantine t ?name () =
  match t.catalog with
  | Some catalog ->
      let count =
        match name with
        | Some name -> (
            match
              Discstore.Catalog.query catalog
                "SELECT COUNT(*) FROM discord_quarantine WHERE blob_name = ?"
                [ Discstore.Catalog.d_text name ]
            with
            | row :: _ -> Discstore.Catalog.req_int row 0
            | [] -> 0)
        | None -> (
            match
              Discstore.Catalog.query catalog
                "SELECT COUNT(*) FROM discord_quarantine" []
            with
            | row :: _ -> Discstore.Catalog.req_int row 0
            | [] -> 0)
      in
      (match name with
      | Some name ->
          Discstore.Catalog.execute catalog
            "DELETE FROM discord_quarantine WHERE blob_name = ?"
            [ Discstore.Catalog.d_text name ]
      | None ->
          Discstore.Catalog.execute catalog "DELETE FROM discord_quarantine" []);
      count
  | None -> (
      match name with
      | Some name ->
          if Hashtbl.mem t.quarantined name then begin
            Hashtbl.remove t.quarantined name;
            1
          end
          else 0
      | None ->
          let count = Hashtbl.length t.quarantined in
          Hashtbl.clear t.quarantined;
          count)
