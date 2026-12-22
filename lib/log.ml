(* One JSON object per line: {"ts":..,"level":..,"event":..,<fields>} *)

let default_sink line =
  prerr_string line;
  prerr_newline ()

let sink = ref default_sink
let set_sink f = sink := f
let reset_sink () = sink := default_sink

let timestamp now =
  let tm = Unix.gmtime now in
  let millis =
    int_of_float ((now -. Float.of_int (int_of_float now)) *. 1000.0)
  in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
    tm.Unix.tm_sec millis

let line ?(level = "info") ?(now = Unix.gettimeofday ()) event fields =
  Yojson.Basic.to_string
    (`Assoc
       ([
          ("ts", `String (timestamp now));
          ("level", `String level);
          ("event", `String event);
        ]
       @ fields))

let event ?level event fields =
  let text = line ?level event fields in
  try !sink text with _ -> ()

let info name fields = event ~level:"info" name fields
let warn name fields = event ~level:"warn" name fields
let error name fields = event ~level:"error" name fields
