open Discord
open Test_util

let test_full_message () =
  let message = load "message.json" |> Message.of_yojson |> ok "message" in
  check_string "message id" (Message.id message) "1000";
  check_string "message channel_id" (Message.channel_id message) "2000";
  check_string "message content" (Message.content message) "hello **world**";
  check_string "message author id" (User.id (Message.author message)) "1";
  check_string "message author username"
    (User.username (Message.author message))
    "tester";
  check_bool "message author bot" (User.bot (Message.author message)) true;
  check_string_opt "message guild_id" (Message.guild_id message) (Some "3000");
  check_int "message type" (Message.type_ message) 0;
  check_bool "message pinned" (Message.pinned message) true;
  check_bool "message tts" (Message.tts message) false;
  check_that (Message.timestamp message <> None);
  check_none "message edited_timestamp" (Message.edited_timestamp message);
  check_int "message attachments" (List.length (Message.attachments message)) 1;
  let attachment = List.hd (Message.attachments message) in
  check_string "attachment name" (Attachment.name attachment) "file.txt";
  check_string_opt "attachment id" (Attachment.id attachment) (Some "4000");
  check_bool "attachment ephemeral" (Attachment.ephemeral attachment) true;
  check_int_opt "attachment duration" (Attachment.duration attachment) (Some 5);
  check_int "message mentions" (List.length (Message.mentions message)) 1;
  check_int "message reactions" (List.length (Message.reactions message)) 1;
  let reaction = List.hd (Message.reactions message) in
  check_int "reaction count" (Reaction.count reaction) 2;
  check_bool "reaction me" (Reaction.me reaction) true;
  check_string "reaction emoji" (Reaction.emoji_identifier reaction) "👍";
  check_int "message embeds" (List.length (Message.embeds message)) 1;
  check_string_opt "embed title"
    (Embed.title (List.hd (Message.embeds message)))
    (Some "Embed");
  check_int "message components" (List.length (Message.components message)) 1;
  check_int "component type"
    (Component.type_of (List.hd (Message.components message)))
    1;
  check_int "message stickers" (List.length (Message.sticker_items message)) 1;
  check_string "sticker name"
    (Sticker.name (List.hd (Message.sticker_items message)))
    "sticker";
  check_some "message member" (Message.member message);
  check_string_opt "message member nick"
    (Option.bind (Message.member message) Member.nick)
    (Some "nick");
  check_string_opt "message nonce" (Message.nonce message) (Some "n");
  check_string_opt "message webhook_id"
    (Message.webhook_id message)
    (Some "6000");
  check_string_opt "message application_id"
    (Message.application_id message)
    (Some "7000");
  check_int "message flags" (Message.flags message) 8;
  check_int_opt "message position" (Message.position message) (Some 3);
  check_some "message referenced_message" (Message.referenced_message message);
  check_string "referenced message id"
    (Message.id (Option.get (Message.referenced_message message)))
    "1001";
  check_some "message thread" (Message.thread message);
  check_int "thread type"
    (Channel.type_ (Option.get (Message.thread message)))
    11;
  check_bool "message mention_everyone" (Message.mention_everyone message) true;
  check_list "message mention_roles"
    (Message.mention_roles message)
    [ "r1"; "r2" ];
  check_int "message mention_channels"
    (List.length (Message.mention_channels message))
    1;
  check_string "mention channel name"
    (let channel = List.hd (Message.mention_channels message) in
     channel.Message.name)
    "general";
  check_some "message interaction" (Message.interaction message);
  check_string "interaction name"
    (let interaction = Option.get (Message.interaction message) in
     interaction.Message.name)
    "cmd";
  check_some "message poll" (Message.poll message);
  check_int "message snapshots"
    (List.length (Message.message_snapshots message))
    1;
  check_string "snapshot content"
    (Message.content
       (let snapshot = List.hd (Message.message_snapshots message) in
        snapshot.Message.message))
    "snap";
  check_some "message role_subscription_data"
    (Message.role_subscription_data message);
  check_some "message activity" (Message.activity message);
  check_string "message channel view id"
    (Channel.id (Message.channel message))
    "2000"

let test_partial_message () =
  let message =
    json {|{"id":"1000"}|} |> Message.of_yojson_partial |> ok "partial message"
  in
  check_string "partial id" (Message.id message) "1000";
  check_string "partial channel_id" (Message.channel_id message) "";
  check_string "partial content" (Message.content message) "";
  check_string "partial author id" (User.id (Message.author message)) "";
  check_int "partial attachments" (List.length (Message.attachments message)) 0;
  check_int "partial embeds" (List.length (Message.embeds message)) 0;
  check_int "partial components" (List.length (Message.components message)) 0;
  check_none "partial member" (Message.member message)

let test_partial_author_override () =
  let author =
    json {|{"id":"9","username":"override"}|} |> User.of_yojson |> ok "author"
  in
  let message =
    json {|{"id":"1000","content":"x"}|}
    |> Message.of_yojson_partial ~author
    |> ok "partial override"
  in
  check_string "override author id" (User.id (Message.author message)) "9";
  check_string "override author username"
    (User.username (Message.author message))
    "override";
  check_string "override content" (Message.content message) "x"

let test_best_effort_lists () =
  let message =
    json
      {|{"id":"1","channel_id":"2","content":"x","author":{"id":"3","username":"u"},"embeds":[{"title":"ok"},{"description":5}],"components":[{"type":2},{"type":1,"components":[{"type":2,"style":1}]}],"mention_roles":["a",5,"b"],"member":{"nick":123}}|}
    |> Message.of_yojson |> ok "best effort"
  in
  check_int "best effort embeds" (List.length (Message.embeds message)) 1;
  check_int "best effort components"
    (List.length (Message.components message))
    2;
  check_list "best effort mention_roles"
    (Message.mention_roles message)
    [ "a"; "b" ];
  check_none "best effort member" (Message.member message);
  let empty =
    json
      {|{"id":"1","channel_id":"2","content":"x","author":{"id":"3","username":"u"},"embeds":[],"components":[]}|}
    |> Message.of_yojson |> ok "empty lists"
  in
  check_int "empty embeds" (List.length (Message.embeds empty)) 0;
  check_int "empty components" (List.length (Message.components empty)) 0

let test_message_errors () =
  is_error "message without id"
    (Message.of_yojson (json {|{"channel_id":"2","content":"x"}|}))
  |> ignore;
  is_error "message without author"
    (Message.of_yojson (json {|{"id":"1","channel_id":"2","content":"x"}|}))
  |> ignore;
  is_error "message without channel"
    (Message.of_yojson (json {|{"id":"1","content":"x","author":{"id":"3"}}|}))
  |> ignore

let test_message_update () =
  let update =
    load "message_update.json" |> Message_update.of_yojson
    |> ok "message update"
  in
  check_string "update id" (Message_update.id update) "1000";
  check_string "update channel_id" (Message_update.channel_id update) "2000";
  check_string_opt "update guild_id"
    (Message_update.guild_id update)
    (Some "3000");
  check_string_opt "update content"
    (Message_update.content update)
    (Some "edited");
  check_some "update author" (Message_update.author update);
  check_int_opt "update type" (Message_update.type_ update) (Some 0);
  check_bool_opt "update pinned" (Message_update.pinned update) (Some true);
  check_int_opt "update flags" (Message_update.flags update) (Some 1);
  check_int_opt "update position" (Message_update.position update) (Some 2);
  check_some "update embeds" (Message_update.embeds update);
  check_int "update embeds length"
    (List.length (Option.get (Message_update.embeds update)))
    1;
  check_list "update mention_roles"
    (Option.get (Message_update.mention_roles update))
    [ "r1" ];
  check_some "update mention_channels" (Message_update.mention_channels update);
  check_some "update thread" (Message_update.thread update);
  check_some "update referenced_message"
    (Message_update.referenced_message update);
  check_some "update interaction" (Message_update.interaction update);
  check_some "update poll" (Message_update.poll update);
  check_some "update snapshots" (Message_update.message_snapshots update);
  check_some "update role_subscription_data"
    (Message_update.role_subscription_data update);
  check_some "update activity" (Message_update.activity update);
  check_some "update reactions" (Message_update.reactions update);
  check_list "update reactions empty"
    (Option.get (Message_update.reactions update))
    []

let test_empty_message_update () =
  let update =
    json {|{"id":"1","channel_id":"2"}|}
    |> Message_update.of_yojson |> ok "empty update"
  in
  check_none "empty update content" (Message_update.content update);
  check_none "empty update author" (Message_update.author update);
  check_none "empty update embeds" (Message_update.embeds update);
  check_none "empty update mentions" (Message_update.mentions update);
  check_none "empty update components" (Message_update.components update);
  check_none "empty update poll" (Message_update.poll update);
  check_none "empty update reactions" (Message_update.reactions update);
  is_error "update without channel_id"
    (Message_update.of_yojson (json {|{"id":"1"}|}))
  |> ignore

let test_attachment_expiry () =
  let attachment url =
    Attachment.of_yojson
      (json (Printf.sprintf {|{"filename":"f.txt","url":"%s"}|} url))
    |> ok "attachment"
  in
  let expected = Int64.to_float (Int64.of_string "0x675e7f4a") in
  let signed =
    attachment
      "https://cdn.discordapp.com/attachments/1/2/f.txt?ex=675e7f4a&is=675f2dca&hm=abc"
  in
  check_that
    (match Attachment.expires_at signed with
    | Some value -> value = expected
    | None -> false);
  check_bool "attachment not expired before expiry"
    (Attachment.is_expired ~now:(expected -. 1.) signed)
    false;
  check_bool "attachment expired after expiry"
    (Attachment.is_expired ~now:(expected +. 1.) signed)
    true;
  let all_digit_hex = attachment "https://example.com/f.txt?ex=67500000" in
  let all_digit_expected = Int64.to_float (Int64.of_string "0x67500000") in
  check_that
    (match Attachment.expires_at all_digit_hex with
    | Some value -> value = all_digit_expected
    | None -> false);
  check_bool "attachment all-digit hex not expired"
    (Attachment.is_expired ~now:(all_digit_expected -. 1.) all_digit_hex)
    false;
  let unsigned =
    attachment "https://cdn.discordapp.com/attachments/1/2/f.txt"
  in
  check_none "attachment expires_at unsigned" (Attachment.expires_at unsigned);
  check_bool "attachment unknown expiry is expired"
    (Attachment.is_expired ~now:0. unsigned)
    true;
  check_none "attachment expires_at invalid"
    (Attachment.expires_at (attachment "https://example.com/f.txt?ex=nope"));
  check_bool "attachment without url is expired"
    (Attachment.is_expired ~now:0.
       (Attachment.of_yojson (json {|{"filename":"f.txt","url":null}|})
       |> ok "attachment without url"))
    true

let () =
  test_full_message ();
  test_partial_message ();
  test_partial_author_override ();
  test_best_effort_lists ();
  test_message_errors ();
  test_message_update ();
  test_empty_message_update ();
  test_attachment_expiry ();
  finish ()
