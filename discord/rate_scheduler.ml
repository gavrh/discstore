type channel = {
  id : string;
  semaphore : Eio.Semaphore.t;
  mutable blocked_until : float;
}

type t = {
  rest : Discord.Rest.t;
  configured : string list;
  channels : (string, channel) Hashtbl.t;
  mutex : Eio.Mutex.t;
  global_semaphore : Eio.Semaphore.t;
  max_in_flight : int;
  global_rps : int;
  mutable global_until : float;
  mutable recent_starts : float list;
  now : unit -> float;
  sleep : float -> unit;
}

let create ~rest ~channels ~max_in_flight_per_channel ~max_global_in_flight
    ~global_rps ~now ~sleep =
  let table = Hashtbl.create 8 in
  List.iter
    (fun id ->
      Hashtbl.replace table id
        {
          id;
          semaphore = Eio.Semaphore.make max_in_flight_per_channel;
          blocked_until = 0.;
        })
    channels;
  {
    rest;
    configured = channels;
    channels = table;
    mutex = Eio.Mutex.create ();
    global_semaphore = Eio.Semaphore.make max_global_in_flight;
    max_in_flight = max_in_flight_per_channel;
    global_rps;
    global_until = 0.;
    recent_starts = [];
    now;
    sleep;
  }

let channel_state t id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      match Hashtbl.find_opt t.channels id with
      | Some channel -> channel
      | None ->
          let channel =
            {
              id;
              semaphore = Eio.Semaphore.make t.max_in_flight;
              blocked_until = 0.;
            }
          in
          Hashtbl.replace t.channels id channel;
          channel)

let global_wait t =
  Eio.Mutex.use_ro t.mutex (fun () -> max 0. (t.global_until -. t.now ()))

let channel_wait t ~channel_id =
  let channel = channel_state t channel_id in
  Eio.Mutex.use_ro t.mutex (fun () ->
      max 0. (channel.blocked_until -. t.now ()))

let score_channel t ~meth ~path_for id =
  let path = path_for id in
  let snapshot = Discord.Rest.rate_limit t.rest meth path in
  let wait_time = Discord.Rest.wait_time t.rest meth path in
  let channel = channel_state t id in
  let now = t.now () in
  let known = snapshot.Discord.Rest.remaining <> None in
  let local_wait =
    Eio.Mutex.use_ro t.mutex (fun () ->
        max
          (max 0. (channel.blocked_until -. now))
          (max 0. (t.global_until -. now)))
  in
  let wait = max (max snapshot.Discord.Rest.wait wait_time) local_wait in
  ((if known then 0 else 1), wait, id)

let select_channel t ~meth ~path_for =
  match t.configured with
  | [] -> invalid_arg "discord backend has no channels"
  | [ single ] -> single
  | channels -> (
      let best =
        List.fold_left
          (fun best id ->
            let score = score_channel t ~meth ~path_for id in
            match best with
            | None -> Some score
            | Some (best_tier, best_wait, _) ->
                let tier, wait, _ = score in
                if tier < best_tier || (tier = best_tier && wait < best_wait)
                then Some score
                else best)
          None channels
      in
      match best with Some (_, _, id) -> id | None -> List.hd channels)

let prune_recent t now =
  t.recent_starts <-
    List.filter (fun started -> now -. started < 1.0) t.recent_starts

let with_slot t ~channel_id ~meth ~path f =
  let _ = (meth, path) in
  let channel = channel_state t channel_id in
  Eio.Semaphore.acquire channel.semaphore;
  Fun.protect
    ~finally:(fun () -> Eio.Semaphore.release channel.semaphore)
    (fun () ->
      Eio.Semaphore.acquire t.global_semaphore;
      Fun.protect
        ~finally:(fun () -> Eio.Semaphore.release t.global_semaphore)
        (fun () ->
          let rec wait () =
            let delay =
              Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
                  let now = t.now () in
                  let gate =
                    max
                      (max 0. (t.global_until -. now))
                      (max 0. (channel.blocked_until -. now))
                  in
                  if gate > 0. then gate
                  else begin
                    prune_recent t now;
                    if List.length t.recent_starts >= t.global_rps then
                      let oldest = List.hd (List.rev t.recent_starts) in
                      max 0.001 (oldest +. 1.0 -. now)
                    else begin
                      t.recent_starts <- now :: t.recent_starts;
                      0.
                    end
                  end)
            in
            if delay > 0. then begin
              t.sleep delay;
              wait ()
            end
          in
          wait ();
          f ()))

let record_rate_limit t ~channel_id ~retry_after ~global =
  let until = t.now () +. max 0. retry_after in
  let channel = channel_state t channel_id in
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      if global then t.global_until <- max t.global_until until;
      channel.blocked_until <- max channel.blocked_until until)
