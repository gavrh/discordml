open Discord
open Test_util

let test_user_partial () =
  let user =
    json {|{"id":"1","username":"name","bot":true}|}
    |> User.Partial.of_yojson |> ok "partial user"
  in
  check_string "partial user id" (User.Partial.id user) "1";
  check_string_opt "partial user username"
    (User.Partial.username user)
    (Some "name");
  check_bool_opt "partial user bot" (User.Partial.bot user) (Some true);
  check_none "partial user global_name" (User.Partial.global_name user);
  is_error "partial user without id"
    (User.Partial.of_yojson (json {|{"username":"name"}|}))
  |> ignore

let test_reaction_partial () =
  let reaction =
    json
      {|{"emoji":{"id":"e","name":"wave"},"count":2,"me":true,"count_details":{"burst":1,"normal":1},"burst_colors":["#fff"],"me_burst":true}|}
    |> Reaction.Partial.of_yojson |> ok "partial reaction"
  in
  check_string "partial reaction emoji"
    (Reaction.Partial.emoji reaction |> Emoji.identifier)
    "wave:e";
  check_int "partial reaction count" (Reaction.Partial.count reaction) 2;
  check_bool "partial reaction me" (Reaction.Partial.me reaction) true;
  check_int "partial reaction burst"
    (Reaction.Count_details.burst (Reaction.Partial.count_details reaction))
    1;
  check_list "partial reaction burst_colors"
    (Reaction.Partial.burst_colors reaction)
    [ "#fff" ];
  let full =
    Reaction.of_yojson ~channel_id:"c" ~message_id:"m"
      (json
         {|{"emoji":{"name":"wave"},"count":2,"me":false,"count_details":{"burst":0,"normal":2}}|})
    |> ok "full reaction"
  in
  check_int "reaction full count" (Reaction.count full) 2;
  check_int "reaction full partial count"
    (Reaction.Partial.count (Reaction.partial full))
    2;
  check_string "reaction full channel" (Reaction.channel_id full) "c"

let test_thread_member_partial () =
  let partial =
    json {|{"user_id":"u","flags":2}|}
    |> Thread_member.Partial.of_yojson |> ok "partial thread member"
  in
  check_string_opt "partial thread member user_id"
    (Thread_member.Partial.user_id partial)
    (Some "u");
  check_int_opt "partial thread member flags"
    (Thread_member.Partial.flags partial)
    (Some 2);
  check_none "partial thread member id" (Thread_member.Partial.id partial);
  let empty =
    json {|{}|} |> Thread_member.Partial.of_yojson |> ok "empty thread member"
  in
  check_none "empty thread member timestamp"
    (Thread_member.Partial.join_timestamp empty);
  let full =
    json {|{"id":"t","user_id":"u","join_timestamp":"now","flags":1}|}
    |> Thread_member.of_yojson |> ok "full thread member"
  in
  check_string_opt "thread member partial user_id"
    (Thread_member.Partial.user_id (Thread_member.partial full))
    (Some "u")

let test_soundboard_partial () =
  let sound =
    json {|{"sound_id":"s","guild_id":"g","name":"Sound"}|}
    |> Soundboard_sound.Partial.of_yojson |> ok "partial sound"
  in
  check_string "partial sound id" (Soundboard_sound.Partial.sound_id sound) "s";
  check_string_opt "partial sound guild"
    (Soundboard_sound.Partial.guild_id sound)
    (Some "g");
  check_string_opt "partial sound name"
    (Soundboard_sound.Partial.name sound)
    (Some "Sound");
  check_none "partial sound volume" (Soundboard_sound.Partial.volume sound);
  is_error "partial sound without id"
    (Soundboard_sound.Partial.of_yojson (json {|{"name":"Sound"}|}))
  |> ignore

let test_poll_answer_partial () =
  let answer =
    json {|{"answer_id":1,"poll_media":{"text":"A"}}|}
    |> Poll.Answer.Partial.of_yojson |> ok "partial poll answer"
  in
  check_int_opt "partial poll answer id"
    (Poll.Answer.Partial.answer_id answer)
    (Some 1);
  check_string_opt "partial poll answer text"
    (Option.bind (Poll.Answer.Partial.media answer) Poll.Media.text)
    (Some "A");
  let missing =
    json {|{}|} |> Poll.Answer.Partial.of_yojson |> ok "empty poll answer"
  in
  check_none "empty poll answer id" (Poll.Answer.Partial.answer_id missing);
  check_none "empty poll answer media" (Poll.Answer.Partial.media missing);
  let full =
    json {|{"answer_id":3,"poll_media":{"text":"B"}}|}
    |> Poll.Answer.of_yojson |> ok "full poll answer"
  in
  check_int_opt "poll answer partial id"
    (Poll.Answer.Partial.answer_id (Poll.Answer.partial full))
    (Some 3)

let test_event_payload_partials () =
  let emoji = json {|{"name":"wave"}|} |> Emoji.of_yojson |> ok "emoji" in
  let reaction =
    Reaction.make ~channel_id:"c" ~message_id:"m" ~emoji ~count:1 ~me:false
      ~count_details:(Reaction.Count_details.make ~burst:0 ~normal:1)
      ~burst_colors:[] ~me_burst:false
  in
  let reaction_payload : Event_payload.Message_reaction.t =
    {
      reaction;
      reaction_partial = Reaction.partial reaction;
      user_id = "u";
      user = None;
      user_partial =
        Some
          {
            User.Partial.id = "u";
            username = None;
            global_name = None;
            discriminator = None;
            avatar = None;
            bot = None;
          };
      details = { burst = false; type_ = 0 };
    }
  in
  check_string "reaction payload partial user"
    (User.Partial.id
       (Option.get
          (Event_payload.Message_reaction.user_partial reaction_payload)))
    "u";
  check_int "reaction payload partial reaction"
    (Reaction.Partial.count
       (Event_payload.Message_reaction.reaction_partial reaction_payload))
    1;
  let answer : Poll.Answer.Partial.t = { answer_id = Some 2; media = None } in
  let vote : Event_payload.Message_poll_vote.t =
    {
      user_id = "u";
      channel_id = "c";
      message_id = "m";
      guild_id = None;
      answer_id = 2;
      answer;
      poll = None;
    }
  in
  check_int_opt "vote payload answer"
    (Poll.Answer.Partial.answer_id
       (Event_payload.Message_poll_vote.answer vote))
    (Some 2);
  let removed : Thread_member.Partial.t =
    { id = None; user_id = Some "u"; join_timestamp = None; flags = None }
  in
  let update : Event_payload.Thread_members_update.t =
    {
      thread_id = "t";
      guild_id = None;
      added = [];
      removed = [];
      removed_user_ids = [ "u" ];
      removed_partial = [ removed ];
      member_count = 0;
      thread = None;
    }
  in
  check_int "thread members update partial count"
    (List.length (Event_payload.Thread_members_update.removed_partial update))
    1;
  let sound : Soundboard_sound.Partial.t =
    {
      sound_id = "s";
      guild_id = Some "g";
      name = None;
      volume = None;
      emoji_id = None;
      emoji_name = None;
      available = None;
      user_id = None;
    }
  in
  let delete : Event_payload.Guild_soundboard_sound_delete.t =
    { guild_id = "g"; sound_id = "s"; sound = Some sound }
  in
  check_string "soundboard delete partial sound"
    (Soundboard_sound.Partial.sound_id
       (Option.get (Event_payload.Guild_soundboard_sound_delete.sound delete)))
    "s";
  check_string "soundboard delete sound_id"
    (Event_payload.Guild_soundboard_sound_delete.sound_id delete)
    "s"

let () =
  test_user_partial ();
  test_reaction_partial ();
  test_thread_member_partial ();
  test_soundboard_partial ();
  test_poll_answer_partial ();
  test_event_payload_partials ();
  finish ()
