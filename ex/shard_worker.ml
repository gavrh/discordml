open Discord.Sharding_manager

let require name =
  match Sys.getenv_opt name with
  | Some value -> value
  | None -> failwith ("missing environment variable " ^ name)

let () =
  let token = require "DISCORDML_TOKEN" in
  let shard_id = int_of_string (require "DISCORDML_SHARD_ID") in
  let shard_count = int_of_string (require "DISCORDML_SHARD_COUNT") in
  let client = Discord.Client.create Discord.Intent.all in
  let send message =
    print_endline (encode_ipc message);
    flush stdout
  in
  Discord.Client.on_ready client (fun _ -> send Ipc_ready);
  Discord.Client.on_shard_error client (fun _ payload ->
      send (Ipc_error (Discord.Event_payload.Shard_error.message payload)));
  Discord.Client.on_shard_disconnect client (fun _ payload ->
      send
        (Ipc_disconnected
           {
             code = Discord.Event_payload.Shard_disconnect.code payload;
             reason = Discord.Event_payload.Shard_disconnect.reason payload;
           }));
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () ->
      let reader =
        Eio.Buf_read.of_flow (Eio.Stdenv.stdin env) ~max_size:1_000_000
      in
      try
        while true do
          let line = Eio.Buf_read.line reader in
          match decode_broadcast line with
          | Some (request, payload) -> send (Ipc_response { request; payload })
          | None -> ()
        done
      with End_of_file -> ());
  Discord.Client.start_shard ~env client token ~shard_id ~shard_count
