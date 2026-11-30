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

let rtp_header ?(first = 0x80) ?(sequence = 0x0102) ?(timestamp = 0x03040506)
    ?(ssrc = 0x0708090a) () =
  let packet = Bytes.make 12 '\000' in
  Bytes.set packet 0 (Char.chr first);
  Bytes.set packet 1 (Char.chr 0x78);
  Bytes.set packet 2 (Char.chr ((sequence lsr 8) land 0xff));
  Bytes.set packet 3 (Char.chr (sequence land 0xff));
  Bytes.set packet 4 (Char.chr ((timestamp lsr 24) land 0xff));
  Bytes.set packet 5 (Char.chr ((timestamp lsr 16) land 0xff));
  Bytes.set packet 6 (Char.chr ((timestamp lsr 8) land 0xff));
  Bytes.set packet 7 (Char.chr (timestamp land 0xff));
  Bytes.set packet 8 (Char.chr ((ssrc lsr 24) land 0xff));
  Bytes.set packet 9 (Char.chr ((ssrc lsr 16) land 0xff));
  Bytes.set packet 10 (Char.chr ((ssrc lsr 8) land 0xff));
  Bytes.set packet 11 (Char.chr (ssrc land 0xff));
  Bytes.unsafe_to_string packet

let test_rtp_parsing () =
  let packet = rtp_header () ^ "abcd" in
  (match Voice.Rtp.parse_header packet with
  | None -> check "rtp header present" false
  | Some header ->
      check_int "rtp version" header.Voice.Rtp.version 2;
      check_int "rtp payload type" header.Voice.Rtp.payload_type 0x78;
      check_int "rtp sequence" header.Voice.Rtp.sequence 0x0102;
      check_int "rtp timestamp" header.Voice.Rtp.timestamp 0x03040506;
      check_int "rtp ssrc" header.Voice.Rtp.ssrc 0x0708090a;
      check_int "rtp header length" header.Voice.Rtp.header_length 12);
  check_string_opt "rtp payload" (Voice.Rtp.payload packet) (Some "abcd");
  check_none "rtp short packet" (Voice.Rtp.parse_header "short");
  check_none "rtp bad version"
    (Voice.Rtp.parse_header (rtp_header ~first:0x40 ()));
  check_none "rtp truncated csrc"
    (Voice.Rtp.parse_header (rtp_header ~first:0x81 ()));
  let csrc_packet = Bytes.make 16 '\000' in
  Bytes.blit_string (rtp_header ~first:0x81 ()) 0 csrc_packet 0 12;
  (match Voice.Rtp.parse_header (Bytes.unsafe_to_string csrc_packet) with
  | Some header ->
      check_int "rtp csrc header length" header.Voice.Rtp.header_length 16
  | None -> check "rtp csrc header" false);
  let extension_header = Bytes.make 20 '\000' in
  Bytes.blit_string (rtp_header ~first:0x90 ()) 0 extension_header 0 12;
  Bytes.set extension_header 15 (Char.chr 1);
  (match Voice.Rtp.parse_header (Bytes.unsafe_to_string extension_header) with
  | Some header ->
      check_int "rtp extension header length" header.Voice.Rtp.header_length 20
  | None -> check "rtp extension header" false);
  check_none "rtp truncated extension"
    (Voice.Rtp.parse_header
       (String.sub (Bytes.unsafe_to_string extension_header) 0 19))

let test_ssrc_and_speaking_maps () =
  let map = Voice.Ssrc_map.create () in
  Voice.Ssrc_map.add map ~ssrc:10 ~user_id:"u1";
  Voice.Ssrc_map.add map ~ssrc:20 ~user_id:"u2";
  check_string_opt "ssrc to user" (Voice.Ssrc_map.user map 10) (Some "u1");
  check_int_opt "user to ssrc" (Voice.Ssrc_map.ssrc map "u1") (Some 10);
  Voice.Ssrc_map.add map ~ssrc:10 ~user_id:"u2";
  check_string_opt "ssrc reassigned" (Voice.Ssrc_map.user map 10) (Some "u2");
  check_none "old user mapping removed" (Voice.Ssrc_map.ssrc map "u1");
  check_none "previous user ssrc removed" (Voice.Ssrc_map.user map 20);
  check_int_opt "user current ssrc" (Voice.Ssrc_map.ssrc map "u2") (Some 10);
  Voice.Ssrc_map.remove_user map "u2";
  check_none "removed user" (Voice.Ssrc_map.ssrc map "u2");
  check_none "removed ssrc" (Voice.Ssrc_map.user map 10);
  let speaking = Voice.Speaking.create () in
  check_bool "unknown ssrc not speaking"
    (Voice.Speaking.is_speaking speaking 5)
    false;
  Voice.Speaking.set speaking ~ssrc:5 ~speaking:true;
  check_bool "ssrc speaking" (Voice.Speaking.is_speaking speaking 5) true;
  Voice.Speaking.set speaking ~ssrc:5 ~speaking:false;
  check_bool "ssrc silent" (Voice.Speaking.is_speaking speaking 5) false;
  Voice.Speaking.remove speaking 5;
  check_bool "ssrc speaking removed"
    (Voice.Speaking.is_speaking speaking 5)
    false

let test_status_report () =
  let status = Voice.Status.create () in
  let report = Voice.Status.to_string status in
  check_that (String.length report > 0);
  check_that (contains report "libopus: ");
  check_that (contains report "libdave: ");
  check_that (contains report "dave protocol: ");
  check_that (contains report "encryption modes: ");
  check_that (contains report "platform: ");
  check_bool "status opus error consistency"
    (Voice.Status.opus status = (Voice.Status.opus_error status = None))
    true;
  check_bool "status dave error consistency"
    (Voice.Status.dave status = (Voice.Status.dave_error status = None))
    true;
  check_list "status encryption modes"
    (Voice.Status.encryption_modes status)
    [ "aead_aes256_gcm_rtpsize"; "aead_xchacha20_poly1305_rtpsize" ]

let test_voice_region () =
  let region =
    json
      {|{"id":"us-east","name":"US East","optimal":true,"deprecated":false,"custom":false}|}
    |> Voice.Region.of_yojson |> ok "voice region"
  in
  check_string "region id" (Voice.Region.id region) "us-east";
  check_string "region name" (Voice.Region.name region) "US East";
  check_bool "region optimal" (Voice.Region.optimal region) true;
  check_bool "region deprecated" (Voice.Region.deprecated region) false;
  check_bool "region custom" (Voice.Region.custom region) false;
  let minimal =
    json {|{"id":"eu","name":"Europe"}|}
    |> Voice.Region.of_yojson |> ok "minimal voice region"
  in
  check_bool "minimal region optimal" (Voice.Region.optimal minimal) false;
  check_bool "minimal region deprecated" (Voice.Region.deprecated minimal) false;
  check_bool "minimal region custom" (Voice.Region.custom minimal) false;
  is_error "region without id"
    (Voice.Region.of_yojson (json {|{"name":"Missing"}|}))
  |> ignore

let () =
  Eio_main.run @@ fun _env ->
  test_public_state_type ();
  test_player_transitions ();
  test_player_adapter ();
  test_rtp_parsing ();
  test_ssrc_and_speaking_maps ();
  test_status_report ();
  test_voice_region ();
  finish ()
