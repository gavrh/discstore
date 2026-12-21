(* Standalone fake Discord for offline script runs: prints its endpoint on
   stdout, then serves until killed. *)
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let fake =
    Fake_discord.start ~sw ~net:(Eio.Stdenv.net env)
      ~clock:(Eio.Stdenv.clock env)
  in
  print_endline (Fake_discord.endpoint fake);
  flush stdout;
  Eio.Fiber.await_cancel ()
