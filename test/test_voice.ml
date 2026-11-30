open Discord
open Test_util

let contains text part =
  let text_length = String.length text in
  let part_length = String.length part in
  let rec search index =
    if index + part_length > text_length then false
    else if String.sub text index part_length = part then true
    else search (index + 1)
  in
  search 0

let test_public_state_type () =
  let states : Voice.state list =
    [
      Voice.Disconnected;
      Voice.Connecting;
      Voice.Connected;
      Voice.Reconnecting;
      Voice.Closed;
    ]
  in
  check_int "voice state count" (List.length states) 5;
  check_int "voice states distinct"
    (List.sort_uniq compare states |> List.length)
    5;
  check_bool "voice disconnected" (List.mem Voice.Disconnected states) true;
  check_bool "voice connecting" (List.mem Voice.Connecting states) true;
  check_bool "voice connected" (List.mem Voice.Connected states) true;
  check_bool "voice reconnecting" (List.mem Voice.Reconnecting states) true;
  check_bool "voice closed" (List.mem Voice.Closed states) true

let test_player_transitions () =
  let player = Voice.Player.create () in
  check_bool "player idle" (Voice.Player.state player = Voice.Player.Idle) true;
  let first =
    Voice.Player.enqueue player
      ~metadata:[ ("name", "first") ]
      (Voice.Player.Pcm_frames [| Array.make 1920 0; Array.make 1920 0 |])
  in
  check_bool "player playing"
    (Voice.Player.state player = Voice.Player.Playing)
    true;
  check_some "player current" (Voice.Player.current player);
  check_int "resource id" (Voice.Player.resource_id first) 1;
  check_bool "resource playing"
    (Voice.Player.resource_state first = Voice.Player.Playing)
    true;
  check_int "resource position" (Voice.Player.resource_position first) 0;
  check_list "resource metadata"
    (Voice.Player.resource_metadata first)
    [ ("name", "first") ];
  let second =
    Voice.Player.enqueue player (Voice.Player.Opus_frames [| "" |])
  in
  check_bool "queued resource pending"
    (Voice.Player.resource_state second = Voice.Player.Pending)
    true;
  Voice.Player.set_volume player 0.25;
  check_bool "player volume" (Voice.Player.volume player = 0.25) true;
  Voice.Player.set_volume player 4.;
  check_bool "player volume clamped high" (Voice.Player.volume player = 1.) true;
  Voice.Player.set_volume player (-4.);
  check_bool "player volume clamped low" (Voice.Player.volume player = 0.) true;
  Voice.Player.pause player;
  check_bool "player paused"
    (Voice.Player.state player = Voice.Player.Paused)
    true;
  check_bool "resource paused"
    (Voice.Player.resource_state first = Voice.Player.Paused)
    true;
  Voice.Player.resume player;
  check_bool "player resumed"
    (Voice.Player.state player = Voice.Player.Playing)
    true;
  check_bool "seek frame source" (Voice.Player.seek player 1) true;
  check_int "seek position" (Voice.Player.resource_position first) 1;
  Voice.Player.skip player;
  check_bool "skipped resource finished"
    (Voice.Player.resource_state first = Voice.Player.Finished)
    true;
  check_bool "next resource playing"
    (Voice.Player.resource_state second = Voice.Player.Playing)
    true;
  check_bool "current after skip"
    (match Voice.Player.current player with
    | Some resource -> Voice.Player.resource_id resource = 2
    | None -> false)
    true;
  Voice.Player.stop player;
  check_bool "player stopped"
    (Voice.Player.state player = Voice.Player.Idle)
    true;
  check_none "player stopped current" (Voice.Player.current player);
  check_bool "stopped resource finished"
    (Voice.Player.resource_state second = Voice.Player.Finished)
    true;
  let callback =
    Voice.Player.enqueue player (Voice.Player.Pcm (fun () -> None))
  in
  check_bool "callback source not seekable" (Voice.Player.seek player 2) false;
  check_int "callback resource id" (Voice.Player.resource_id callback) 3;
  Voice.Player.clear player;
  Voice.Player.stop player

let test_player_adapter () =
  let adapter =
    Voice.Adapter.create ~name:"frames" (fun () -> Voice.Player.Pcm_frames [||])
  in
  check_string "adapter name" (Voice.Adapter.name adapter) "frames";
  check_bool "adapter source"
    (match Voice.Adapter.source adapter with
    | Voice.Player.Pcm_frames frames -> Array.length frames = 0
    | _ -> false)
    true

let () =
  Eio_main.run @@ fun _env ->
  test_public_state_type ();
  test_player_transitions ();
  test_player_adapter ();
  finish ()
