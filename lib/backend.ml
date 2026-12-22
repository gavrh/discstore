module type S = sig
  type t

  val close : t -> unit
  val catalog : t -> Catalog.t
  val config : t -> Config.t

  val volume_add :
    t ->
    ?guild_id:string ->
    ?channel_id:string ->
    ?max_file_bytes:int ->
    ?id:string ->
    unit ->
    Catalog.volume

  val volumes : t -> Catalog.volume list
  val clear_quarantine : ?name:string -> t -> int
  val put : t -> name:string -> string -> Catalog.object_info
  val put_preview : t -> object_id:string -> string -> Catalog.chunk
  val get_preview : t -> string -> string option
  val get : t -> string -> string
  val range_slices : t -> string -> offset:int -> length:int -> string Seq.t
  val read_range : t -> string -> offset:int -> length:int -> string
  val list : t -> Catalog.object_info list
  val stat : t -> string -> Catalog.object_info * Catalog.chunk list
  val remove : t -> string -> unit
  val gc : ?now:float -> ?grace:float -> t -> Store.gc_report
  val scrub : ?checksum:bool -> t -> Store.scrub_report
  val repair : ?checksum:bool -> t -> Store.repair_report
  val rebuild : ?channels:string list -> t -> Store.rebuild_report
  val fsck : t -> Store.fsck_report
end

type t =
  | Pack : {
      module_ : (module S with type t = 'a);
      value : 'a;
      on_close : unit -> unit;
    }
      -> t

let pack : type a.
    ?on_close:(unit -> unit) -> (module S with type t = a) -> a -> t =
 fun ?(on_close = fun () -> ()) (module M) value ->
  Pack { module_ = (module M); value; on_close }

module Local_store = struct
  include Store.Local

  let clear_quarantine ?name:_ _ = 0
end

let create_local config =
  let store = Store.Local.create config in
  pack (module Local_store : S with type t = Store.Local.t) store

let of_local_store store =
  pack (module Local_store : S with type t = Store.Local.t) store

let close (Pack { module_ = (module M); value; on_close }) =
  Fun.protect ~finally:on_close (fun () -> M.close value)

let catalog (Pack { module_ = (module M); value; _ }) = M.catalog value
let config (Pack { module_ = (module M); value; _ }) = M.config value

let volume_add (Pack { module_ = (module M); value; _ }) ?guild_id ?channel_id
    ?max_file_bytes ?id () =
  M.volume_add value ?guild_id ?channel_id ?max_file_bytes ?id ()

let volumes (Pack { module_ = (module M); value; _ }) = M.volumes value

let clear_quarantine ?name (Pack { module_ = (module M); value; _ }) =
  M.clear_quarantine ?name value

let put (Pack { module_ = (module M); value; _ }) ~name data =
  M.put value ~name data

let put_preview (Pack { module_ = (module M); value; _ }) ~object_id data =
  M.put_preview value ~object_id data

let get_preview (Pack { module_ = (module M); value; _ }) id =
  M.get_preview value id

let get (Pack { module_ = (module M); value; _ }) id = M.get value id

let range_slices (Pack { module_ = (module M); value; _ }) id ~offset ~length =
  M.range_slices value id ~offset ~length

let read_range (Pack { module_ = (module M); value; _ }) id ~offset ~length =
  M.read_range value id ~offset ~length

let list (Pack { module_ = (module M); value; _ }) = M.list value
let stat (Pack { module_ = (module M); value; _ }) id = M.stat value id
let remove (Pack { module_ = (module M); value; _ }) id = M.remove value id

let gc ?now ?grace (Pack { module_ = (module M); value; _ }) =
  M.gc ?now ?grace value

let scrub ?checksum (Pack { module_ = (module M); value; _ }) =
  M.scrub ?checksum value

let repair ?checksum (Pack { module_ = (module M); value; _ }) =
  M.repair ?checksum value

let rebuild ?channels (Pack { module_ = (module M); value; _ }) =
  M.rebuild ?channels value

let fsck (Pack { module_ = (module M); value; _ }) = M.fsck value
