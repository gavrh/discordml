open Discord.Sharding_manager

let rec find_arg name = function
  | key :: value :: _ when key = name -> Some value
  | _ :: rest -> find_arg name rest
  | [] -> None

let shard_id =
  match find_arg "--shard-id" (List.tl (Array.to_list Sys.argv)) with
  | Some value -> int_of_string value
  | None -> int_of_string (Sys.getenv "DISCORDML_SHARD_ID")

let shard_count =
  match find_arg "--shard-count" (List.tl (Array.to_list Sys.argv)) with
  | Some value -> int_of_string value
  | None -> int_of_string (Sys.getenv "DISCORDML_SHARD_COUNT")

let mode = Option.value (Sys.getenv_opt "FAKE_SHARD_MODE") ~default:"ready"

let send message =
  print_endline (encode_ipc message);
  flush stdout

let echo_broadcasts () =
  Eio_main.run @@ fun env ->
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
  with End_of_file -> ()

let () =
  ignore shard_id;
  ignore shard_count;
  match mode with
  | "crash" ->
      send Ipc_ready;
      Unix.sleepf 0.02;
      exit 1
  | "noisy" ->
      let token = Option.value (Sys.getenv_opt "DISCORDML_TOKEN") ~default:"" in
      Printf.printf "worker token=%s\n%!" token;
      Printf.eprintf "worker secret=%s\n%!" token;
      send Ipc_ready;
      echo_broadcasts ()
  | "oversized" ->
      print_endline (String.make 1_050_000 'x');
      flush stdout;
      send Ipc_ready;
      echo_broadcasts ()
  | "silent" -> echo_broadcasts ()
  | _ ->
      send (Ipc_status (Printf.sprintf "shard %d of %d" shard_id shard_count));
      send Ipc_ready;
      echo_broadcasts ()
