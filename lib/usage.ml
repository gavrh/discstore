(* Informational usage totals; never used to cap or reject writes. *)

type t = {
  volumes : Catalog.volume list;
  guilds : (string * int) list;
  total_used_bytes : int;
  unhealthy : int;
}

let of_volumes (volumes : Catalog.volume list) =
  let guilds =
    List.fold_left
      (fun acc (volume : Catalog.volume) ->
        let current =
          Option.value ~default:0 (List.assoc_opt volume.guild_id acc)
        in
        (volume.guild_id, current + volume.used_bytes)
        :: List.remove_assoc volume.guild_id acc)
      [] volumes
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  {
    volumes;
    guilds;
    total_used_bytes =
      List.fold_left
        (fun acc (volume : Catalog.volume) -> acc + volume.used_bytes)
        0 volumes;
    unhealthy =
      List.length
        (List.filter
           (fun (volume : Catalog.volume) -> volume.health <> "healthy")
           volumes);
  }

let compute catalog = of_volumes (Catalog.list_volumes catalog)

let display_id id = if id = "" then "-" else id

let to_text usage =
  let buffer = Buffer.create 256 in
  Buffer.add_string buffer "volume\tguild\tchannel\tused_bytes\thealth\n";
  List.iter
    (fun (volume : Catalog.volume) ->
      Printf.bprintf buffer "%s\t%s\t%s\t%d\t%s\n" volume.id
        (display_id volume.guild_id)
        (display_id volume.channel_id)
        volume.used_bytes volume.health)
    usage.volumes;
  Buffer.add_string buffer "\nguild\tused_bytes\n";
  List.iter
    (fun (guild, used) ->
      Printf.bprintf buffer "%s\t%d\n" (display_id guild) used)
    usage.guilds;
  Printf.bprintf buffer "\ntotal_used_bytes\t%d\n" usage.total_used_bytes;
  Buffer.contents buffer
