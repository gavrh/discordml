open Discord
open Test_util

let field name json = Yojson.Safe.Util.member name json

let has_field name = function
  | `Assoc fields -> List.mem_assoc name fields
  | _ -> false

let test_status_serialization () =
  check_string "status online"
    (Presence.status_to_string Presence.Online)
    "online";
  check_string "status idle" (Presence.status_to_string Presence.Idle) "idle";
  check_string "status dnd" (Presence.status_to_string Presence.Dnd) "dnd";
  check_string "status invisible"
    (Presence.status_to_string Presence.Invisible)
    "invisible";
  check_int "activity type playing"
    (Presence.activity_type_to_int Presence.Playing)
    0;
  check_int "activity type streaming"
    (Presence.activity_type_to_int Presence.Streaming)
    1;
  check_int "activity type listening"
    (Presence.activity_type_to_int Presence.Listening)
    2;
  check_int "activity type watching"
    (Presence.activity_type_to_int Presence.Watching)
    3;
  check_int "activity type custom"
    (Presence.activity_type_to_int Presence.Custom)
    4;
  check_int "activity type competing"
    (Presence.activity_type_to_int Presence.Competing)
    5;
  check_int "activity type unknown"
    (Presence.activity_type_to_int (Presence.Unknown 9))
    9;
  check_that (Presence.activity_type_of_int 1 = Presence.Streaming);
  check_that (Presence.activity_type_of_int 5 = Presence.Competing);
  check_that (Presence.activity_type_of_int 9 = Presence.Unknown 9)

let test_activity_serialization () =
  let emoji =
    json {|{"id":"e","name":"wave","animated":true}|}
    |> Emoji.of_yojson |> ok "activity emoji"
  in
  let activity =
    Presence.make_activity ~type_:Presence.Streaming
      ~url:"https://example.com/live"
      ~timestamps:{ Presence.start = Some 1; end_ = Some 2 }
      ~application_id:"app" ~details:"detail" ~state:"state" ~emoji
      ~party:
        {
          Presence.id = Some "party";
          size = Some { Presence.current_size = 1; max_size = 4 };
        }
      ~assets:
        {
          Presence.large_image = Some "large";
          large_text = Some "large text";
          small_image = Some "small";
          small_text = Some "small text";
        }
      ~secrets:
        {
          Presence.join = Some "join";
          spectate = Some "spectate";
          match_ = Some "match";
        }
      ~instance:true ~flags:2
      ~buttons:
        [ { Presence.label = "Watch"; url = "https://example.com/watch" } ]
      ~name:"Stream" ()
  in
  let encoded = Presence.activity_to_yojson activity in
  check_string "activity name"
    (field "name" encoded |> Yojson.Safe.Util.to_string)
    "Stream";
  check_int "activity type" (field "type" encoded |> Yojson.Safe.Util.to_int) 1;
  check_string "activity url"
    (field "url" encoded |> Yojson.Safe.Util.to_string)
    "https://example.com/live";
  check_int "activity timestamp start"
    (field "start" (field "timestamps" encoded) |> Yojson.Safe.Util.to_int)
    1;
  check_int "activity timestamp end"
    (field "end" (field "timestamps" encoded) |> Yojson.Safe.Util.to_int)
    2;
  check_string "activity application"
    (field "application_id" encoded |> Yojson.Safe.Util.to_string)
    "app";
  check_string "activity details"
    (field "details" encoded |> Yojson.Safe.Util.to_string)
    "detail";
  check_string "activity state"
    (field "state" encoded |> Yojson.Safe.Util.to_string)
    "state";
  check_string "activity emoji name"
    (field "name" (field "emoji" encoded) |> Yojson.Safe.Util.to_string)
    "wave";
  check_bool "activity emoji animated"
    (field "animated" (field "emoji" encoded) |> Yojson.Safe.Util.to_bool)
    true;
  check_string "activity party id"
    (field "id" (field "party" encoded) |> Yojson.Safe.Util.to_string)
    "party";
  check_int "activity party size"
    (field "size" (field "party" encoded)
    |> Yojson.Safe.Util.to_list |> List.hd |> Yojson.Safe.Util.to_int)
    1;
  check_string "activity large image"
    (field "large_image" (field "assets" encoded) |> Yojson.Safe.Util.to_string)
    "large";
  check_string "activity join secret"
    (field "join" (field "secrets" encoded) |> Yojson.Safe.Util.to_string)
    "join";
  check_bool "activity instance"
    (field "instance" encoded |> Yojson.Safe.Util.to_bool)
    true;
  check_int "activity flags"
    (field "flags" encoded |> Yojson.Safe.Util.to_int)
    2;
  check_string "activity button label"
    (field "label"
       (List.hd (field "buttons" encoded |> Yojson.Safe.Util.to_list))
    |> Yojson.Safe.Util.to_string)
    "Watch";
  check "activity created_at omitted" (not (has_field "created_at" encoded));
  let default = Presence.make_activity ~name:"Game" () in
  check_int "default activity type" default.Presence.type_ 0;
  check_none "default activity url" default.Presence.url;
  check_int "default activity created_at" default.Presence.created_at 0;
  check_int "default activity flags" default.Presence.flags 0;
  check_list "default activity buttons" default.Presence.buttons []

let test_presence_payload () =
  let activity =
    Presence.make_activity ~type_:Presence.Playing ~details:"detail"
      ~name:"Game" ()
  in
  let payload =
    Discord_private.P_shard.presence_payload
      ~status:(Presence.status_to_string Presence.Dnd)
      ~activities:[ Presence.activity_to_yojson activity ]
      ~afk:true ~since:(Some 42)
  in
  check_int "presence op" (field "op" payload |> Yojson.Safe.Util.to_int) 3;
  let data = field "d" payload in
  check_string "presence status"
    (field "status" data |> Yojson.Safe.Util.to_string)
    "dnd";
  check_bool "presence afk" (field "afk" data |> Yojson.Safe.Util.to_bool) true;
  check_int "presence since" (field "since" data |> Yojson.Safe.Util.to_int) 42;
  let activities = field "activities" data |> Yojson.Safe.Util.to_list in
  check_int "presence activities" (List.length activities) 1;
  let encoded = List.hd activities in
  check_string "presence activity name"
    (field "name" encoded |> Yojson.Safe.Util.to_string)
    "Game";
  check_int "presence activity type"
    (field "type" encoded |> Yojson.Safe.Util.to_int)
    0;
  let empty =
    Discord_private.P_shard.presence_payload ~status:"online" ~activities:[]
      ~afk:false ~since:None
  in
  let empty_data = field "d" empty in
  check "presence since null" (field "since" empty_data = `Null);
  check_int "presence empty activities"
    (List.length (field "activities" empty_data |> Yojson.Safe.Util.to_list))
    0

let test_pre_ready_presence () =
  let client = Client.create 0 in
  check_none "user before ready" (Client.user client);
  let expect_failure name f =
    match f () with
    | () -> check name false
    | exception Failure msg ->
        check_string (name ^ " message") msg "client: not ready"
  in
  expect_failure "set_presence before ready" (fun () ->
      Client.set_presence client ~status:Client.Online ());
  expect_failure "clear_presence before ready" (fun () ->
      Client.clear_presence client)

let () =
  test_status_serialization ();
  test_activity_serialization ();
  test_presence_payload ();
  test_pre_ready_presence ();
  finish ()
