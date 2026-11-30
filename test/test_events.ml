open Discord
open Test_util

let test_voice_state () =
  let state =
    load "voice_state.json" |> Voice_state.of_yojson |> ok "voice state"
  in
  check_string_opt "voice guild_id" (Voice_state.guild_id state) (Some "g");
  check_string_opt "voice channel_id" (Voice_state.channel_id state) (Some "c");
  check_string "voice user_id" (Voice_state.user_id state) "u";
  check_string "voice session_id" (Voice_state.session_id state) "session";
  check_some "voice member" (Voice_state.member state);
  check_bool_opt "voice deaf" (Voice_state.deaf state) (Some false);
  check_bool_opt "voice mute" (Voice_state.mute state) (Some true);
  check_bool_opt "voice self_deaf" (Voice_state.self_deaf state) (Some false);
  check_bool_opt "voice self_mute" (Voice_state.self_mute state) (Some true);
  check_bool_opt "voice self_stream"
    (Voice_state.self_stream state)
    (Some false);
  check_bool_opt "voice self_video" (Voice_state.self_video state) (Some true);
  check_bool_opt "voice suppress" (Voice_state.suppress state) (Some false);
  check_some "voice request_to_speak_timestamp"
    (Voice_state.request_to_speak_timestamp state);
  let minimal =
    json {|{"user_id":"u","session_id":"s"}|}
    |> Voice_state.of_yojson |> ok "minimal voice state"
  in
  check_none "minimal voice guild_id" (Voice_state.guild_id minimal);
  check_none "minimal voice channel_id" (Voice_state.channel_id minimal);
  check_none "minimal voice member" (Voice_state.member minimal);
  check_none "minimal voice deaf" (Voice_state.deaf minimal);
  is_error "voice state without user"
    (Voice_state.of_yojson (json {|{"session_id":"s"}|}))
  |> ignore

let test_typing () =
  let typing =
    json
      {|{"channel_id":"c","guild_id":"g","user_id":"u","timestamp":1234567890,"member":{"user":{"id":"u","username":"a"}}}|}
    |> Typing.of_yojson |> ok "typing"
  in
  check_string "typing channel_id" (Typing.channel_id typing) "c";
  check_string_opt "typing guild_id" (Typing.guild_id typing) (Some "g");
  check_string "typing user_id" (Typing.user_id typing) "u";
  check_string_opt "typing timestamp" (Typing.timestamp typing)
    (Some "1234567890");
  check_some "typing member" (Typing.member typing);
  let string_timestamp =
    json
      {|{"channel_id":"c","user_id":"u","timestamp":"2026-01-01","guild_id":5}|}
    |> Typing.of_yojson |> ok "string typing"
  in
  check_string_opt "typing string timestamp"
    (Typing.timestamp string_timestamp)
    (Some "2026-01-01");
  check_none "typing bad guild_id" (Typing.guild_id string_timestamp);
  let bad_member =
    json {|{"channel_id":"c","user_id":"u","member":{"nick":1}}|}
    |> Typing.of_yojson |> ok "bad member typing"
  in
  check_none "typing bad member" (Typing.member bad_member);
  is_error "typing without channel"
    (Typing.of_yojson (json {|{"user_id":"u"}|}))
  |> ignore

let test_event_payload_records () =
  let delete =
    {
      Event_payload.Message_delete.id = "m";
      channel_id = "c";
      guild_id = Some "g";
      message = None;
    }
  in
  check_string "delete id" (Event_payload.Message_delete.id delete) "m";
  check_string "delete channel_id"
    (Event_payload.Message_delete.channel_id delete)
    "c";
  check_string_opt "delete guild_id"
    (Event_payload.Message_delete.guild_id delete)
    (Some "g");
  check_none "delete message" (Event_payload.Message_delete.message delete);
  let guild_delete =
    { Event_payload.Guild_delete.id = "g"; unavailable = true; guild = None }
  in
  check_bool "guild delete unavailable"
    (Event_payload.Guild_delete.unavailable guild_delete)
    true;
  check_none "guild delete guild"
    (Event_payload.Guild_delete.guild guild_delete);
  let voice_server =
    {
      Event_payload.Voice_server_update.token = "t";
      guild_id = "g";
      endpoint = Some "endpoint";
    }
  in
  check_string "voice endpoint"
    (Option.get (Event_payload.Voice_server_update.endpoint voice_server))
    "endpoint";
  let permission =
    {
      Event_payload.Application_command_permissions_update.id = "p";
      type_ = 1;
      permission = false;
    }
  in
  check_string "permission id"
    (Event_payload.Application_command_permissions_update.permission_id
       permission)
    "p";
  check_int "permission type"
    (Event_payload.Application_command_permissions_update.permission_type
       permission)
    1;
  check_bool "permission flag"
    (Event_payload.Application_command_permissions_update.permission_permission
       permission)
    false

let test_reaction_event_payload () =
  let emoji =
    json {|{"id":"e","name":"wave","animated":true}|}
    |> Emoji.of_yojson |> ok "emoji"
  in
  let details = Reaction.Count_details.make ~burst:1 ~normal:2 in
  let reaction =
    Reaction.make ~channel_id:"c" ~message_id:"m" ~emoji ~count:3 ~me:true
      ~count_details:details ~burst_colors:[ "#ffffff" ] ~me_burst:true
  in
  let payload =
    {
      Event_payload.Message_reaction.reaction;
      reaction_partial = Reaction.partial reaction;
      user_id = "u";
      user = None;
      user_partial = None;
      details = { Event_payload.Reaction_details.burst = true; type_ = 1 };
    }
  in
  check_string "reaction event user_id"
    (Event_payload.Message_reaction.user_id payload)
    "u";
  check_int "reaction event partial count"
    (Reaction.Partial.count
       (Event_payload.Message_reaction.reaction_partial payload))
    3;
  check_string "reaction event emoji"
    (Reaction.emoji_identifier
       (Event_payload.Message_reaction.reaction payload))
    "wave:e";
  check_bool "reaction event burst"
    (Event_payload.Reaction_details.burst
       (Event_payload.Message_reaction.details payload))
    true;
  check_int "reaction count_details burst"
    (Reaction.Count_details.burst
       (Reaction.count_details
          (Event_payload.Message_reaction.reaction payload)))
    1

let test_client_empty_cache () =
  let client = Client.create Intent.all in
  check_none "empty client user" (Client.user client);
  check_none "empty client token" (Client.token client);
  check_none "empty client guild" (Client.guild client "g");
  check_none "empty client channel" (Client.channel client "c");
  check_none "empty client member"
    (Client.member client ~guild_id:"g" ~user_id:"u");
  check_none "empty client presence"
    (Client.presence client ~guild_id:"g" ~user_id:"u");
  check_none "empty client message"
    (Client.message client ~channel_id:"c" ~message_id:"m");
  check_none "empty client user_by_id" (Client.user_by_id client "u");
  check_none "empty client role" (Client.role client ~guild_id:"g" ~role_id:"r");
  check_list "empty client guilds" (Client.guilds client) [];
  check_list "empty client channels" (Client.channels client ~guild_id:"g") [];
  check_list "empty client members" (Client.members client ~guild_id:"g") [];
  check_list "empty client messages" (Client.messages client ~channel_id:"c") []

let test_client_lifecycle () =
  let client = Client.create Intent.all in
  check_bool "client not ready" (Client.is_ready client) false;
  check_none "client ready_at" (Client.ready_at client);
  check_none "client ready_timestamp" (Client.ready_timestamp client);
  check_none "client uptime" (Client.uptime client);
  check_none "client ping" (Client.ping client);
  check_int "client shard count" (Client.shard_count client) 0;
  check_list "client shards" (Client.shards client) [];
  Client.on_debug client (fun _ _ -> ());
  Client.on_warn client (fun _ _ -> ());
  Client.on_error client (fun _ _ -> ());
  Client.on_invalidated client (fun _ _ -> ());
  Client.on_shard_ready client (fun _ _ -> ());
  Client.on_shard_resume client (fun _ _ -> ());
  Client.on_shard_disconnect client (fun _ _ -> ());
  Client.on_shard_error client (fun _ _ -> ());
  Client.on_shard_reconnecting client (fun _ _ -> ());
  Client.on_guild_member_available client (fun _ _ -> ());
  Client.on_stage_instance_create client (fun _ _ -> ());
  Client.on_stage_instance_update client (fun _ _ _ -> ());
  Client.on_stage_instance_delete client (fun _ _ -> ());
  Client.destroy client;
  check_bool "destroyed client not ready" (Client.is_ready client) false;
  check_none "destroyed client ready_at" (Client.ready_at client)

let test_shard_event_payloads () =
  let ready = { Event_payload.Shard_ready.shard_id = 3 } in
  check_int "shard ready id" (Event_payload.Shard_ready.shard_id ready) 3;
  let resume =
    { Event_payload.Shard_resume.shard_id = 3; replayed_events = Some 12 }
  in
  check_int "shard resume id" (Event_payload.Shard_resume.shard_id resume) 3;
  check_int_opt "shard resume replayed"
    (Event_payload.Shard_resume.replayed_events resume)
    (Some 12);
  let disconnect =
    {
      Event_payload.Shard_disconnect.shard_id = 3;
      code = 4009;
      reason = "Session timed out";
    }
  in
  check_int "shard disconnect code"
    (Event_payload.Shard_disconnect.code disconnect)
    4009;
  check_string "shard disconnect reason"
    (Event_payload.Shard_disconnect.reason disconnect)
    "Session timed out";
  let error = { Event_payload.Shard_error.shard_id = 3; message = "boom" } in
  check_string "shard error message"
    (Event_payload.Shard_error.message error)
    "boom";
  let reconnecting =
    { Event_payload.Shard_reconnecting.shard_id = 3; delay = 2.5 }
  in
  check_bool "shard reconnecting delay"
    (Event_payload.Shard_reconnecting.delay reconnecting = 2.5)
    true;
  let invalidated = { Event_payload.Invalidated.reason = "session invalid" } in
  check_string "invalidated reason"
    (Event_payload.Invalidated.reason invalidated)
    "session invalid";
  let log =
    {
      Event_payload.Log.source = Event_payload.Log.Shard 3;
      message = "connected";
    }
  in
  check_string "log message" (Event_payload.Log.message log) "connected";
  check_bool "log shard source"
    (match Event_payload.Log.source log with
    | Event_payload.Log.Shard 3 -> true
    | _ -> false)
    true

let test_stage_event_payload () =
  let instance =
    json
      {|{"id":"s","guild_id":"g","channel_id":"c","topic":"Topic","privacy_level":2,"discoverable_disabled":true,"guild_scheduled_event_id":"e"}|}
    |> Stage_instance.of_yojson |> ok "stage instance"
  in
  let payload =
    {
      Event_payload.Stage_instance_delete.guild_id = "g";
      channel_id = "c";
      stage_instance = Some instance;
    }
  in
  check_string "stage delete guild_id"
    (Event_payload.Stage_instance_delete.guild_id payload)
    "g";
  check_string "stage delete channel_id"
    (Event_payload.Stage_instance_delete.channel_id payload)
    "c";
  check_string "stage delete instance id"
    (Stage_instance.id
       (Option.get (Event_payload.Stage_instance_delete.stage_instance payload)))
    "s";
  let empty =
    {
      Event_payload.Stage_instance_delete.guild_id = "g";
      channel_id = "c";
      stage_instance = None;
    }
  in
  check_none "stage delete missing instance"
    (Event_payload.Stage_instance_delete.stage_instance empty)

let test_guild_member_available_payload () =
  let member =
    json {|{"user":{"id":"u","username":"a"}}|}
    |> Member.of_yojson |> ok "available member"
  in
  let payload =
    { Event_payload.Guild_member_available.guild_id = "g"; member }
  in
  check_string "available guild_id"
    (Event_payload.Guild_member_available.guild_id payload)
    "g";
  check_string "available member user"
    (User.id
       (Member.user (Event_payload.Guild_member_available.member payload)))
    "u"

let () =
  test_voice_state ();
  test_typing ();
  test_event_payload_records ();
  test_reaction_event_payload ();
  test_client_empty_cache ();
  test_client_lifecycle ();
  test_shard_event_payloads ();
  test_stage_event_payload ();
  test_guild_member_available_payload ();
  finish ()
