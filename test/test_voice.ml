open Discord
open Test_util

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

let () =
  test_public_state_type ();
  finish ()
