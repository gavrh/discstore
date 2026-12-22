(* In-process counters and gauges rendered in Prometheus text format. *)

type kind = Counter | Gauge
type key = string * (string * string) list

let lock = Mutex.create ()
let kinds : (string, kind * string) Hashtbl.t = Hashtbl.create 32
let values : (key, float) Hashtbl.t = Hashtbl.create 64

let with_lock f =
  Mutex.lock lock;
  Fun.protect ~finally:(fun () -> Mutex.unlock lock) f

let normalize labels =
  List.sort (fun (a, _) (b, _) -> String.compare a b) labels

let register kind name help =
  if not (Hashtbl.mem kinds name) then Hashtbl.replace kinds name (kind, help)

let add ?(labels = []) ?(help = "") name amount =
  with_lock (fun () ->
      register Counter name help;
      let key = (name, normalize labels) in
      let current = Option.value ~default:0.0 (Hashtbl.find_opt values key) in
      Hashtbl.replace values key (current +. amount))

let incr ?labels ?help name = add ?labels ?help name 1.0

let set ?(labels = []) ?(help = "") name value =
  with_lock (fun () ->
      register Gauge name help;
      Hashtbl.replace values (name, normalize labels) value)

let get ?(labels = []) name =
  with_lock (fun () -> Hashtbl.find_opt values (name, normalize labels))

let reset () =
  with_lock (fun () ->
      Hashtbl.reset kinds;
      Hashtbl.reset values)

let escape_label value =
  let buffer = Buffer.create (String.length value) in
  String.iter
    (function
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '"' -> Buffer.add_string buffer "\\\""
      | '\n' -> Buffer.add_string buffer "\\n"
      | c -> Buffer.add_char buffer c)
    value;
  Buffer.contents buffer

let format_value value =
  if Float.is_integer value && Float.abs value < 1e15 then
    Printf.sprintf "%.0f" value
  else Printf.sprintf "%.6f" value

let format_sample name labels value =
  let labels =
    match labels with
    | [] -> ""
    | labels ->
        "{"
        ^ String.concat ","
            (List.map
               (fun (k, v) -> Printf.sprintf "%s=\"%s\"" k (escape_label v))
               labels)
        ^ "}"
  in
  Printf.sprintf "%s%s %s\n" name labels (format_value value)

type sample = {
  name : string;
  kind : kind;
  help : string;
  labels : (string * string) list;
  value : float;
}

let sample ?(labels = []) ?(help = "") kind name value =
  { name; kind; help; labels = normalize labels; value }

let snapshot () =
  with_lock (fun () ->
      Hashtbl.fold
        (fun (name, labels) value acc ->
          let kind, help =
            Option.value ~default:(Counter, "") (Hashtbl.find_opt kinds name)
          in
          { name; kind; help; labels; value } :: acc)
        values [])

let render samples =
  let samples = samples @ snapshot () in
  let names =
    List.sort_uniq String.compare (List.map (fun s -> s.name) samples)
  in
  let buffer = Buffer.create 1024 in
  List.iter
    (fun name ->
      let group =
        List.filter (fun s -> s.name = name) samples
        |> List.sort (fun a b -> compare a.labels b.labels)
      in
      let first = List.hd group in
      if first.help <> "" then
        Printf.bprintf buffer "# HELP %s %s\n" name first.help;
      Printf.bprintf buffer "# TYPE %s %s\n" name
        (match first.kind with Counter -> "counter" | Gauge -> "gauge");
      List.iter
        (fun s ->
          Buffer.add_string buffer (format_sample s.name s.labels s.value))
        group)
    names;
  Buffer.contents buffer
