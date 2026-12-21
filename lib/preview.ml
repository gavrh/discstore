type outcome = Generated of string | Skipped of string | Failed of string

type entry = { id : string; name : string; outcome : outcome }

type report = {
  entries : entry list;
  generated : int;
  skipped : int;
  failed : int;
}

let generate config backend (obj : Catalog.object_info) =
  match Thumbnail.precheck config ~name:obj.name ~size:obj.size with
  | Some reason -> Skipped reason
  | None -> (
      try
        let data = Backend.get backend obj.id in
        match Thumbnail.encode config ~name:obj.name data with
        | Thumbnail.Skipped reason -> Skipped reason
        | Thumbnail.Failed reason -> Failed reason
        | Thumbnail.Encoded preview ->
            let catalog = Backend.catalog backend in
            let chunk_id = Crypto.chunk_id preview in
            if
              List.mem chunk_id (Catalog.object_chunk_ids catalog obj.id)
            then Failed "preview duplicates an object chunk"
            else begin
              let chunk =
                Backend.put_preview backend ~object_id:obj.id preview
              in
              Catalog.set_preview_ref catalog ~object_id:obj.id
                ~preview_ref:(Some chunk.id);
              Generated chunk.id
            end
      with exn -> Failed (Printexc.to_string exn))

let has_usable_preview catalog (obj : Catalog.object_info) =
  match obj.preview_ref with
  | None -> false
  | Some chunk_id ->
      Catalog.get_chunk catalog chunk_id <> None
      && Catalog.has_present_location catalog chunk_id

let take count xs =
  let rec loop count acc = function
    | _ when count <= 0 -> List.rev acc
    | [] -> List.rev acc
    | x :: rest -> loop (count - 1) (x :: acc) rest
  in
  loop count [] xs

let run ?limit config backend =
  let catalog = Backend.catalog backend in
  if not config.Config.thumbnails_enabled then
    { entries = []; generated = 0; skipped = 0; failed = 0 }
  else
    let candidates =
      Catalog.list_objects catalog
      |> List.filter (fun (obj : Catalog.object_info) ->
             (match Media.kind_of_name obj.name with
             | Media.Image | Media.Video -> true
             | Media.Audio | Media.Text | Media.Other -> false)
             && not (has_usable_preview catalog obj))
    in
    let candidates =
      match limit with Some n -> take n candidates | None -> candidates
    in
    let generate_entry (obj : Catalog.object_info) =
      let outcome =
        try generate config backend obj with
        | exn -> Failed (Printexc.to_string exn)
      in
      { id = obj.id; name = obj.name; outcome }
    in
    let entries = List.map generate_entry candidates in
    let count select =
      List.fold_left
        (fun acc entry -> if select entry.outcome then acc + 1 else acc)
        0 entries
    in
    {
      entries;
      generated = count (function Generated _ -> true | _ -> false);
      skipped = count (function Skipped _ -> true | _ -> false);
      failed = count (function Failed _ -> true | _ -> false);
    }
