open Discord
open Test_util

let test_permission () =
  let view = Permission.of_string "1024" in
  check_int64 "permission string" view 1024L;
  check_int64 "permission int" (Permission.of_yojson (`Int 8)) 8L;
  check_int64 "permission intlit" (Permission.of_yojson (`Intlit "16")) 16L;
  check_int64 "permission float" (Permission.of_yojson (`Float 4.9)) 4L;
  check_int64 "permission null" (Permission.of_yojson `Null) 0L;
  check_int64 "permission bool" (Permission.of_yojson (`Bool true)) 0L;
  check_string "permission to_string" (Permission.to_string 8L) "8";
  check_bool "permission has"
    (Permission.has
       (Int64.logor Permission.view_channel Permission.send_messages)
       Permission.view_channel)
    true;
  check_bool "permission has_any"
    (Permission.has_any 0L Permission.administrator)
    false;
  check_bool "permission has_all"
    (Permission.has_all
       (Int64.logor Permission.administrator Permission.view_channel)
       (Int64.logor Permission.administrator Permission.view_channel))
    true;
  check_bool "permission missing bit"
    (Permission.has_all 1024L Permission.administrator)
    false;
  check_that
    (match Permission.of_string_result "nope" with
    | Error _ -> true
    | Ok _ -> false);
  check_int64 "permission invalid string" (Permission.of_string "nope") 0L;
  check_int64 "permission administrator" Permission.administrator 8L

let test_intent () =
  check_bool "intent guilds" (Intent.has Intent.all Intent.guilds) true;
  check_bool "intent message content"
    (Intent.has Intent.privileged Intent.message_content)
    true;
  check_bool "intent privileged presences"
    (Intent.has Intent.privileged Intent.guild_presences)
    true;
  check_bool "intent standard excludes privileged"
    (Intent.has Intent.standard Intent.message_content)
    false;
  check_bool "intent standard any"
    (Intent.has_any Intent.standard Intent.message_content)
    false;
  check_bool "intent all includes standard"
    (Intent.has_all Intent.all Intent.guild_messages)
    true;
  check_bool "intent all includes privileged"
    (Intent.has_all Intent.all Intent.privileged)
    true;
  check_int "intent guilds value" Intent.guilds 1;
  check_int "intent polls"
    ( Intent.has Intent.all Intent.direct_message_polls |> fun value ->
      if value then 1 else 0 )
    1

let test_user () =
  let user =
    json
      {|{"id":"1","username":"name","global_name":"Global","discriminator":"0","avatar":"a","bot":true}|}
    |> User.of_yojson |> ok "user"
  in
  check_string "user id" (User.id user) "1";
  check_string "user username" (User.username user) "name";
  check_string_opt "user global_name" (User.global_name user) (Some "Global");
  check_string_opt "user discriminator" (User.discriminator user) (Some "0");
  check_string_opt "user avatar" (User.avatar user) (Some "a");
  check_bool "user bot" (User.bot user) true;
  let minimal = json {|{"id":"2"}|} |> User.of_yojson |> ok "minimal user" in
  check_string "minimal username" (User.username minimal) "";
  check_bool "minimal bot" (User.bot minimal) false;
  check_none "minimal global_name" (User.global_name minimal);
  is_error "user without id" (User.of_yojson (json {|{"username":"x"}|}))
  |> ignore

let test_attachment () =
  let attachment =
    json
      {|{"id":"a","filename":"f.png","content_type":"image/png","description":"d","size":10,"url":"https://u","proxy_url":"https://p","height":2,"width":3,"ephemeral":true,"duration":4,"waveform":"w","flags":5}|}
    |> Attachment.of_yojson |> ok "attachment"
  in
  check_string_opt "attachment id" (Attachment.id attachment) (Some "a");
  check_string "attachment name" (Attachment.name attachment) "f.png";
  check_string "attachment content" (Attachment.content attachment) "";
  check_string_opt "attachment content_type"
    (Attachment.content_type attachment)
    (Some "image/png");
  check_string_opt "attachment description"
    (Attachment.description attachment)
    (Some "d");
  check_int_opt "attachment size" (Attachment.size attachment) (Some 10);
  check_string_opt "attachment url"
    (Attachment.url attachment)
    (Some "https://u");
  check_string_opt "attachment proxy_url"
    (Attachment.proxy_url attachment)
    (Some "https://p");
  check_int_opt "attachment height" (Attachment.height attachment) (Some 2);
  check_int_opt "attachment width" (Attachment.width attachment) (Some 3);
  check_bool "attachment ephemeral" (Attachment.ephemeral attachment) true;
  check_int_opt "attachment duration" (Attachment.duration attachment) (Some 4);
  check_string_opt "attachment waveform"
    (Attachment.waveform attachment)
    (Some "w");
  check_int_opt "attachment flags" (Attachment.flags attachment) (Some 5);
  let created = Attachment.create ~name:"n" "content" in
  check_string "created attachment name" (Attachment.name created) "n";
  check_string "created attachment content"
    (Attachment.content created)
    "content";
  check_none "created attachment content_type" (Attachment.content_type created);
  let upload =
    Attachment.Upload.create ~content_type:"text/plain" ~name:"u.txt" "body"
  in
  check_string "upload name" (Attachment.Upload.name upload) "u.txt";
  check_string "upload content" (Attachment.Upload.content upload) "body";
  check_string_opt "upload content_type"
    (Attachment.Upload.content_type upload)
    (Some "text/plain");
  is_error "attachment without filename"
    (Attachment.of_yojson (json {|{"id":"a"}|}))
  |> ignore

let test_embed () =
  let embed =
    json
      {|{"title":"T","type":"rich","description":"D","url":"https://e","timestamp":"2026-01-01","color":1,"footer":{"text":"F","icon_url":"fi"},"image":{"url":"https://i","height":1,"width":2},"thumbnail":{"url":"https://t"},"video":{"url":"https://v"},"provider":{"name":"P","url":"https://p"},"author":{"name":"A","url":"https://a","icon_url":"ai"},"fields":[{"name":"n","value":"v"},{"name":"m","value":"w","inline":true}]}|}
    |> Embed.of_yojson |> ok "embed"
  in
  check_string_opt "embed title" (Embed.title embed) (Some "T");
  check_string_opt "embed type" (Embed.type_ embed) (Some "rich");
  check_string_opt "embed description" (Embed.description embed) (Some "D");
  check_string_opt "embed url" (Embed.url embed) (Some "https://e");
  check_string_opt "embed timestamp" (Embed.timestamp embed) (Some "2026-01-01");
  check_int_opt "embed color" (Embed.color embed) (Some 1);
  check_string "embed footer"
    (Option.get (Embed.footer embed)).Embed.Footer.text "F";
  check_string "embed image url"
    (Option.get (Embed.image embed)).Embed.Image.url "https://i";
  check_string "embed thumbnail url"
    (Option.get (Embed.thumbnail embed)).Embed.Image.url "https://t";
  check_string_opt "embed video url"
    (Option.map (fun value -> value.Embed.Video.url) (Embed.video embed)
    |> Option.join)
    (Some "https://v");
  check_string_opt "embed provider name"
    (Option.map (fun value -> value.Embed.Provider.name) (Embed.provider embed)
    |> Option.join)
    (Some "P");
  check_string "embed author"
    (Option.get (Embed.author embed)).Embed.Author.name "A";
  check_int "embed fields" (List.length (Embed.fields embed)) 2;
  check_bool "embed default inline"
    (List.hd (Embed.fields embed)).Embed.Field.inline false;
  check_bool "embed inline" (List.nth (Embed.fields embed) 1).Embed.Field.inline
    true;
  is_error "embed invalid field"
    (Embed.of_yojson (json {|{"fields":[{"name":"n"}]}|}))
  |> ignore;
  is_error "embed invalid author"
    (Embed.of_yojson (json {|{"author":{"url":"https://a"}}|}))
  |> ignore

let test_emoji () =
  let emoji =
    json
      {|{"id":"1","name":"n","roles":["r"],"require_colons":true,"managed":true,"animated":true,"available":true}|}
    |> Emoji.of_yojson |> ok "emoji"
  in
  check_string "emoji identifier" (Emoji.identifier emoji) "n:1";
  check_list "emoji roles" (Emoji.roles emoji) [ "r" ];
  check_bool "emoji require_colons" (Emoji.require_colons emoji) true;
  check_bool "emoji managed" (Emoji.managed emoji) true;
  check_bool "emoji animated" (Emoji.animated emoji) true;
  check_bool "emoji available" (Emoji.available emoji) true;
  let id_only = json {|{"id":"1"}|} |> Emoji.of_yojson |> ok "id emoji" in
  check_string "emoji id identifier" (Emoji.identifier id_only) "1";
  let name_only = json {|{"name":"n"}|} |> Emoji.of_yojson |> ok "name emoji" in
  check_string "emoji name identifier" (Emoji.identifier name_only) "n";
  let empty = json {|{}|} |> Emoji.of_yojson |> ok "empty emoji" in
  check_string "emoji empty identifier" (Emoji.identifier empty) ""

let test_role () =
  let role =
    json
      {|{"id":"r","name":"Role","color":7,"hoist":true,"position":2,"permissions":"8","managed":true,"mentionable":true,"icon":"i","unicode_emoji":"u"}|}
    |> Role.of_yojson |> ok "role"
  in
  check_string "role id" (Role.id role) "r";
  check_string "role name" (Role.name role) "Role";
  check_int "role color" (Role.color role) 7;
  check_bool "role hoist" (Role.hoist role) true;
  check_int "role position" (Role.position role) 2;
  check_int64 "role permissions" (Role.permissions role) 8L;
  check_bool "role managed" (Role.managed role) true;
  check_bool "role mentionable" (Role.mentionable role) true;
  check_string_opt "role icon" (Role.icon role) (Some "i");
  check_string_opt "role unicode_emoji" (Role.unicode_emoji role) (Some "u");
  let int_permissions =
    json {|{"id":"r","name":"R","permissions":16}|}
    |> Role.of_yojson |> ok "role int permissions"
  in
  check_int64 "role int permissions" (Role.permissions int_permissions) 16L;
  is_error "role without id" (Role.of_yojson (json {|{"name":"R"}|})) |> ignore

let test_member () =
  let member =
    json
      {|{"user":{"id":"u","username":"a"},"nick":"n","roles":["r",5],"joined_at":"2026-01-01","premium_since":null,"deaf":true,"mute":false,"pending":true,"communication_disabled_until":"2026-01-02","avatar":"av"}|}
    |> Member.of_yojson |> ok "member"
  in
  check_string "member user id" (User.id (Member.user member)) "u";
  check_string_opt "member nick" (Member.nick member) (Some "n");
  check_list "member roles" (Member.roles member) [ "r" ];
  check_string_opt "member joined_at" (Member.joined_at member)
    (Some "2026-01-01");
  check_none "member premium_since" (Member.premium_since member);
  check_bool "member deaf" (Member.deaf member) true;
  check_bool "member mute" (Member.mute member) false;
  check_bool "member pending" (Member.pending member) true;
  check_string_opt "member communication_disabled_until"
    (Member.communication_disabled_until member)
    (Some "2026-01-02");
  check_string_opt "member avatar" (Member.avatar member) (Some "av");
  let user =
    json {|{"id":"u2","username":"b"}|} |> User.of_yojson |> ok "user"
  in
  let partial =
    json {|{"nick":"p"}|}
    |> Member.of_yojson_partial ~user
    |> ok "partial member"
  in
  check_string "partial member user" (User.id (Member.user partial)) "u2";
  check_string_opt "partial member nick" (Member.nick partial) (Some "p");
  is_error "member without user" (Member.of_yojson (json {|{"nick":"n"}|}))
  |> ignore

let test_presence () =
  let presence = load "presence.json" |> Presence.of_yojson |> ok "presence" in
  check_string "presence user" (User.id (Presence.user presence)) "u1";
  check_string_opt "presence guild_id" (Presence.guild_id presence) (Some "g");
  check_string "presence status" (Presence.status presence) "online";
  check_int "presence activities" (List.length (Presence.activities presence)) 1;
  let activity = List.hd (Presence.activities presence) in
  check_string "activity name" activity.Presence.name "Game";
  check_int "activity type" activity.Presence.type_ 0;
  check_string_opt "activity url" activity.Presence.url
    (Some "https://example.com/game");
  check_int "activity created_at" activity.Presence.created_at 123;
  check_int_opt "activity timestamps start"
    (Option.bind activity.Presence.timestamps (fun value ->
         value.Presence.start))
    (Some 1);
  check_int_opt "activity timestamps end"
    (Option.bind activity.Presence.timestamps (fun value -> value.Presence.end_))
    (Some 2);
  check_string_opt "activity application_id" activity.Presence.application_id
    (Some "app");
  check_string_opt "activity details" activity.Presence.details (Some "d");
  check_string_opt "activity state" activity.Presence.state (Some "s");
  check_string_opt "activity emoji"
    (Option.bind activity.Presence.emoji Emoji.name)
    (Some "e");
  check_string_opt "activity party id"
    (Option.bind activity.Presence.party (fun value -> value.Presence.id))
    (Some "p");
  check_int "activity party size"
    (Option.bind activity.Presence.party (fun value ->
         Option.map (fun size -> size.Presence.current_size) value.Presence.size)
    |> Option.get)
    1;
  check_string_opt "activity assets large_image"
    (Option.bind activity.Presence.assets (fun value ->
         value.Presence.large_image))
    (Some "li");
  check_string_opt "activity secrets match"
    (Option.bind activity.Presence.secrets (fun value -> value.Presence.match_))
    (Some "m");
  check_bool_opt "activity instance" activity.Presence.instance (Some true);
  check_int "activity flags" activity.Presence.flags 1;
  check_int "activity buttons" (List.length activity.Presence.buttons) 1;
  check_string "activity button label"
    (List.hd activity.Presence.buttons).Presence.label "b";
  let client_status = Option.get (Presence.client_status presence) in
  check_string_opt "client desktop" client_status.Presence.desktop
    (Some "online");
  check_string_opt "client mobile" client_status.Presence.mobile (Some "idle");
  check_string_opt "client web" client_status.Presence.web (Some "dnd");
  let defaults =
    json {|{"user":{"id":"u"},"activities":[{"type":1},{"name":"Good"}]}|}
    |> Presence.of_yojson |> ok "default presence"
  in
  check_string "default presence status" (Presence.status defaults) "offline";
  check_int "malformed activity dropped"
    (List.length (Presence.activities defaults))
    1;
  check_none "default client_status" (Presence.client_status defaults)

let test_sticker () =
  let sticker =
    json
      {|{"id":"s","name":"Sticker","description":"d","tags":"t","type":2,"format_type":3,"available":true,"guild_id":"g","sort_value":4}|}
    |> Sticker.of_yojson |> ok "sticker"
  in
  check_string "sticker id" (Sticker.id sticker) "s";
  check_string "sticker name" (Sticker.name sticker) "Sticker";
  check_string_opt "sticker description"
    (Sticker.description sticker)
    (Some "d");
  check_string_opt "sticker tags" (Sticker.tags sticker) (Some "t");
  check_int "sticker type" (Sticker.type_ sticker) 2;
  check_int "sticker format_type" (Sticker.format_type sticker) 3;
  check_bool "sticker available" (Sticker.available sticker) true;
  check_string_opt "sticker guild_id" (Sticker.guild_id sticker) (Some "g");
  check_int_opt "sticker sort_value" (Sticker.sort_value sticker) (Some 4);
  is_error "sticker without name" (Sticker.of_yojson (json {|{"id":"s"}|}))
  |> ignore

let test_invite () =
  let invite = load "invite.json" |> Invite.of_yojson |> ok "invite" in
  check_int "invite type" (Invite.type_ invite) 0;
  check_string "invite code" (Invite.code invite) "abc";
  let guild = Option.get (Invite.guild invite) in
  check_string "invite guild id" guild.Invite.id "g";
  check_string "invite guild name" guild.Invite.name "G";
  check_list "invite guild features" guild.Invite.features [ "A" ];
  check_int "invite guild verification" guild.Invite.verification_level 1;
  check_int "invite guild premium count" guild.Invite.premium_subscription_count
    2;
  check_string "invite channel id"
    (Channel.id (Option.get (Invite.channel invite)))
    "c";
  check_string "invite inviter"
    (User.id (Option.get (Invite.inviter invite)))
    "u";
  check_int_opt "invite target_type" (Invite.target_type invite) (Some 1);
  check_string "invite target_user"
    (User.id (Option.get (Invite.target_user invite)))
    "u2";
  check_int_opt "invite presence count"
    (Invite.approximate_presence_count invite)
    (Some 10);
  check_int_opt "invite member count"
    (Invite.approximate_member_count invite)
    (Some 20);
  check_some "invite expires_at" (Invite.expires_at invite);
  let stage = Option.get (Invite.stage_instance invite) in
  check_int "invite stage participant_count" stage.Invite.participant_count 3;
  check_int "invite stage speaker_count" stage.Invite.speaker_count 1;
  check_string "invite stage topic" stage.Invite.topic "topic";
  check_int "invite stage members" (List.length stage.Invite.members) 1;
  check_string "invite scheduled event"
    (Guild_scheduled_event.id
       (Option.get (Invite.guild_scheduled_event invite)))
    "se";
  is_error "invite without code" (Invite.of_yojson (json {|{}|})) |> ignore

let test_webhook () =
  let webhook = load "webhook.json" |> Webhook.of_yojson |> ok "webhook" in
  check_string "webhook id" (Webhook.id webhook) "w";
  check_int "webhook type" (Webhook.type_ webhook) 1;
  check_string_opt "webhook guild_id" (Webhook.guild_id webhook) (Some "g");
  check_string_opt "webhook channel_id" (Webhook.channel_id webhook) (Some "c");
  check_string "webhook user" (User.id (Option.get (Webhook.user webhook))) "u";
  check_string_opt "webhook name" (Webhook.name webhook) (Some "hook");
  check_string_opt "webhook avatar" (Webhook.avatar webhook) (Some "a");
  check_string_opt "webhook token" (Webhook.token webhook)
    (Some "fake-webhook-token");
  check_string "webhook source guild"
    (Option.get (Webhook.source_guild webhook)).Webhook.id "sg";
  check_string "webhook source channel"
    (Channel.id (Option.get (Webhook.source_channel webhook)))
    "sc";
  check_string_opt "webhook url" (Webhook.url webhook)
    (Some "https://discord.com/api/webhooks/w/fake-webhook-token");
  is_error "webhook without id" (Webhook.of_yojson (json {|{}|})) |> ignore

let test_audit_log () =
  let log = load "audit_log.json" |> Audit_log.of_yojson |> ok "audit log" in
  check_int "audit entries" (List.length (Audit_log.audit_log_entries log)) 2;
  check_int "audit users" (List.length (Audit_log.users log)) 1;
  check_int "audit webhooks" (List.length (Audit_log.webhooks log)) 1;
  check_int "audit integrations" (List.length (Audit_log.integrations log)) 1;
  check_int "audit threads" (List.length (Audit_log.threads log)) 1;
  check_int "audit commands"
    (List.length (Audit_log.application_commands log))
    1;
  check_int "audit rules" (List.length (Audit_log.auto_moderation_rules log)) 1;
  check_int "audit scheduled events"
    (List.length (Audit_log.guild_scheduled_events log))
    1;
  let entry = List.hd (Audit_log.audit_log_entries log) in
  check_string "entry id" entry.Audit_log.id "a1";
  check_int "entry action_type" entry.Audit_log.action_type 10;
  check_string_opt "entry reason" entry.Audit_log.reason (Some "why");
  check_int "entry changes" (List.length entry.Audit_log.changes) 6;
  let changes = entry.Audit_log.changes in
  let change index = List.nth changes index in
  check_string "change key" (change 0).Audit_log.key "name";
  check_that ((change 0).Audit_log.old_value = Some (Audit_log.String "old"));
  check_that ((change 1).Audit_log.new_value = Some (Audit_log.Integer 2));
  check_that ((change 2).Audit_log.new_value = Some (Audit_log.Bool false));
  check_that ((change 3).Audit_log.old_value = Some (Audit_log.Strings []));
  check_that
    ((change 3).Audit_log.new_value = Some (Audit_log.Strings [ "a"; "b" ]));
  (match (change 4).Audit_log.old_value with
  | Some (Audit_log.Roles roles) ->
      check_string "role change" (Role.id (List.hd roles)) "r1"
  | _ -> check "role change variant" false);
  check_none "role change null" (change 4).Audit_log.new_value;
  (match (change 5).Audit_log.old_value with
  | Some (Audit_log.Overwrites overwrites) ->
      check_string "overwrite change"
        (Channel.Overwrite.id (List.hd overwrites))
        "r1"
  | _ -> check "overwrite change variant" false);
  let options = Option.get entry.Audit_log.options in
  check_string_opt "entry options application" options.Audit_log.application_id
    (Some "app");
  check_int_opt "entry options count" options.Audit_log.count (Some 2);
  check_string_opt "entry options type" options.Audit_log.type_ (Some "5");
  check_string_opt "entry options integration_type"
    options.Audit_log.integration_type (Some "discord");
  let second = List.nth (Audit_log.audit_log_entries log) 1 in
  check_that
    ((List.hd second.Audit_log.changes).Audit_log.new_value
   = Some Audit_log.Null);
  check_string_opt "entry string option type"
    (Option.get second.Audit_log.options).Audit_log.type_ (Some "string-type")

let test_auto_moderation () =
  let rule =
    json
      {|{"id":"r","guild_id":"g","name":"Rule","creator_id":"u","event_type":1,"trigger_type":1,"trigger_metadata":{"keyword_filter":["bad",1],"regex_patterns":["x"],"presets":[1,2],"allow_list":["ok"],"mention_total_limit":3,"mention_raid_protection_enabled":true},"actions":[{"type":1,"metadata":{"channel_id":"c","duration_seconds":60,"custom_message":"m"}},{"type":2}],"enabled":true,"exempt_roles":["r1"],"exempt_channels":["c1"]}|}
    |> Auto_moderation.of_yojson |> ok "auto moderation"
  in
  check_string "automod id" (Auto_moderation.id rule) "r";
  check_string "automod guild_id" (Auto_moderation.guild_id rule) "g";
  check_string "automod name" (Auto_moderation.name rule) "Rule";
  check_string "automod creator" (Auto_moderation.creator_id rule) "u";
  check_int "automod event_type" (Auto_moderation.event_type rule) 1;
  check_int "automod trigger_type" (Auto_moderation.trigger_type rule) 1;
  let metadata = Auto_moderation.trigger_metadata rule in
  check_list "automod keywords" metadata.Auto_moderation.keyword_filter
    [ "bad" ];
  check_list "automod regex" metadata.Auto_moderation.regex_patterns [ "x" ];
  check_list "automod presets" metadata.Auto_moderation.presets [ 1; 2 ];
  check_list "automod allow" metadata.Auto_moderation.allow_list [ "ok" ];
  check_int_opt "automod mention limit"
    metadata.Auto_moderation.mention_total_limit (Some 3);
  check_bool "automod raid protection"
    metadata.Auto_moderation.mention_raid_protection_enabled true;
  let actions = Auto_moderation.actions rule in
  check_int "automod actions" (List.length actions) 2;
  let first = List.hd actions in
  check_int "automod action type" first.Auto_moderation.type_ 1;
  let action_metadata = Option.get first.Auto_moderation.metadata in
  check_string_opt "automod action channel"
    action_metadata.Auto_moderation.channel_id (Some "c");
  check_int_opt "automod action duration"
    action_metadata.Auto_moderation.duration_seconds (Some 60);
  check_string_opt "automod action message"
    action_metadata.Auto_moderation.custom_message (Some "m");
  check_none "automod second action metadata"
    (List.nth actions 1).Auto_moderation.metadata;
  check_bool "automod enabled" (Auto_moderation.enabled rule) true;
  check_list "automod exempt_roles" (Auto_moderation.exempt_roles rule) [ "r1" ];
  check_list "automod exempt_channels"
    (Auto_moderation.exempt_channels rule)
    [ "c1" ];
  let action =
    json {|{"type":3,"metadata":null}|}
    |> Auto_moderation.action_of_yojson |> ok "automod action"
  in
  check_int "standalone action type" action.Auto_moderation.type_ 3;
  check_none "standalone action metadata" action.Auto_moderation.metadata

let test_scheduled_event () =
  let event =
    json
      {|{"id":"e","guild_id":"g","channel_id":"c","creator_id":"u","name":"Event","description":"d","scheduled_start_time":"start","scheduled_end_time":"end","privacy_level":2,"status":1,"entity_type":3,"entity_id":"x","entity_metadata":{"location":"here"},"creator":{"id":"u","username":"a"},"user_count":5,"image":"i"}|}
    |> Guild_scheduled_event.of_yojson |> ok "scheduled event"
  in
  check_string "event id" (Guild_scheduled_event.id event) "e";
  check_string "event guild_id" (Guild_scheduled_event.guild_id event) "g";
  check_string_opt "event channel_id"
    (Guild_scheduled_event.channel_id event)
    (Some "c");
  check_string_opt "event creator_id"
    (Guild_scheduled_event.creator_id event)
    (Some "u");
  check_string "event name" (Guild_scheduled_event.name event) "Event";
  check_string_opt "event description"
    (Guild_scheduled_event.description event)
    (Some "d");
  check_string "event start"
    (Guild_scheduled_event.scheduled_start_time event)
    "start";
  check_string_opt "event end"
    (Guild_scheduled_event.scheduled_end_time event)
    (Some "end");
  check_int "event privacy" (Guild_scheduled_event.privacy_level event) 2;
  check_int "event status" (Guild_scheduled_event.status event) 1;
  check_int "event entity_type" (Guild_scheduled_event.entity_type event) 3;
  check_string_opt "event entity_id"
    (Guild_scheduled_event.entity_id event)
    (Some "x");
  check_string_opt "event location"
    (Option.bind (Guild_scheduled_event.entity_metadata event) (fun value ->
         value.Guild_scheduled_event.location))
    (Some "here");
  check_string "event creator"
    (User.id (Option.get (Guild_scheduled_event.creator event)))
    "u";
  check_int_opt "event user_count"
    (Guild_scheduled_event.user_count event)
    (Some 5);
  check_string_opt "event image" (Guild_scheduled_event.image event) (Some "i");
  let defaults =
    json {|{"id":"e","guild_id":"g","name":"E"}|}
    |> Guild_scheduled_event.of_yojson |> ok "default event"
  in
  check_string "default event start"
    (Guild_scheduled_event.scheduled_start_time defaults)
    "";
  check_none "default event entity_metadata"
    (Guild_scheduled_event.entity_metadata defaults)

let test_stage_instance () =
  let stage =
    json
      {|{"id":"s","guild_id":"g","channel_id":"c","topic":"Topic","privacy_level":2,"discoverable_disabled":true,"guild_scheduled_event_id":"e"}|}
    |> Stage_instance.of_yojson |> ok "stage instance"
  in
  check_string "stage id" (Stage_instance.id stage) "s";
  check_string "stage guild_id" (Stage_instance.guild_id stage) "g";
  check_string "stage channel_id" (Stage_instance.channel_id stage) "c";
  check_string "stage topic" (Stage_instance.topic stage) "Topic";
  check_int "stage privacy" (Stage_instance.privacy_level stage) 2;
  check_bool "stage discoverable_disabled"
    (Stage_instance.discoverable_disabled stage)
    true;
  check_string_opt "stage event id"
    (Stage_instance.guild_scheduled_event_id stage)
    (Some "e");
  let defaults =
    json {|{"id":"s","guild_id":"g","channel_id":"c","topic":"T"}|}
    |> Stage_instance.of_yojson |> ok "default stage"
  in
  check_int "default stage privacy" (Stage_instance.privacy_level defaults) 0;
  check_bool "default stage discoverable"
    (Stage_instance.discoverable_disabled defaults)
    false

let test_soundboard () =
  let sound =
    json
      {|{"name":"Sound","sound_id":"s","volume":0.5,"emoji_id":"e","emoji_name":"n","guild_id":"g","available":true,"user_id":"u"}|}
    |> Soundboard_sound.of_yojson |> ok "soundboard"
  in
  check_string "sound name" (Soundboard_sound.name sound) "Sound";
  check_string "sound id" (Soundboard_sound.sound_id sound) "s";
  check_that (Soundboard_sound.volume sound = 0.5);
  check_string_opt "sound emoji_id" (Soundboard_sound.emoji_id sound) (Some "e");
  check_string_opt "sound emoji_name"
    (Soundboard_sound.emoji_name sound)
    (Some "n");
  check_string_opt "sound guild_id" (Soundboard_sound.guild_id sound) (Some "g");
  check_bool "sound available" (Soundboard_sound.available sound) true;
  check_string_opt "sound user_id" (Soundboard_sound.user_id sound) (Some "u");
  let defaults =
    json {|{"name":"S","sound_id":"s"}|}
    |> Soundboard_sound.of_yojson |> ok "default sound"
  in
  check_that (Soundboard_sound.volume defaults = 0.);
  check_bool "default sound available"
    (Soundboard_sound.available defaults)
    false

let test_entitlement () =
  let entitlement =
    json
      {|{"id":"e","sku_id":"s","application_id":"a","user_id":"u","type":1,"deleted":true,"starts_at":"start","ends_at":"end","guild_id":"g","consumed":true}|}
    |> Entitlement.of_yojson |> ok "entitlement"
  in
  check_string "entitlement id" (Entitlement.id entitlement) "e";
  check_string "entitlement sku" (Entitlement.sku_id entitlement) "s";
  check_string "entitlement application"
    (Entitlement.application_id entitlement)
    "a";
  check_string_opt "entitlement user"
    (Entitlement.user_id entitlement)
    (Some "u");
  check_int "entitlement type" (Entitlement.type_ entitlement) 1;
  check_bool "entitlement deleted" (Entitlement.deleted entitlement) true;
  check_string_opt "entitlement start"
    (Entitlement.starts_at entitlement)
    (Some "start");
  check_string_opt "entitlement end"
    (Entitlement.ends_at entitlement)
    (Some "end");
  check_string_opt "entitlement guild"
    (Entitlement.guild_id entitlement)
    (Some "g");
  check_bool_opt "entitlement consumed"
    (Entitlement.consumed entitlement)
    (Some true);
  let defaults =
    json {|{"id":"e","sku_id":"s","application_id":"a"}|}
    |> Entitlement.of_yojson |> ok "default entitlement"
  in
  check_int "default entitlement type" (Entitlement.type_ defaults) 0;
  check_bool "default entitlement deleted" (Entitlement.deleted defaults) false;
  check_none "default entitlement consumed" (Entitlement.consumed defaults)

let test_subscription () =
  let subscription =
    json
      {|{"id":"s","user_id":"u","sku_ids":["a",1,"b"],"entitlement_ids":["e"],"renewal_sku_ids":["r"],"current_period_start":"start","current_period_end":"end","status":1,"canceled_at":"cancel","created_at":"created"}|}
    |> Subscription.of_yojson |> ok "subscription"
  in
  check_string "subscription id" (Subscription.id subscription) "s";
  check_string "subscription user" (Subscription.user_id subscription) "u";
  check_list "subscription skus"
    (Subscription.sku_ids subscription)
    [ "a"; "b" ];
  check_list "subscription entitlements"
    (Subscription.entitlement_ids subscription)
    [ "e" ];
  check_list "subscription renewals"
    (Subscription.renewal_sku_ids subscription)
    [ "r" ];
  check_string "subscription start"
    (Subscription.current_period_start subscription)
    "start";
  check_string "subscription end"
    (Subscription.current_period_end subscription)
    "end";
  check_int "subscription status" (Subscription.status subscription) 1;
  check_string_opt "subscription canceled"
    (Subscription.canceled_at subscription)
    (Some "cancel");
  check_string "subscription created"
    (Subscription.created_at subscription)
    "created";
  let defaults =
    json
      {|{"id":"s","user_id":"u","current_period_start":"a","current_period_end":"b","created_at":"c"}|}
    |> Subscription.of_yojson |> ok "default subscription"
  in
  check_list "default subscription skus" (Subscription.sku_ids defaults) [];
  check_none "default subscription canceled" (Subscription.canceled_at defaults);
  is_error "subscription without created_at"
    (Subscription.of_yojson
       (json
          {|{"id":"s","user_id":"u","current_period_start":"a","current_period_end":"b"}|}))
  |> ignore

let test_channel_variants () =
  let text =
    json
      {|{"id":"c","type":0,"guild_id":"g","name":"general","position":1,"parent_id":"p","nsfw":true,"flags":2,"permissions":"1024","topic":"t","last_message_id":"m","rate_limit_per_user":5,"default_auto_archive_duration":60,"default_thread_rate_limit_per_user":10,"permission_overwrites":[{"id":"r","type":0,"allow":"1024","deny":"8"}]}|}
    |> Channel.of_yojson |> ok "text channel"
  in
  check_string "channel id" (Channel.id text) "c";
  check_int "channel type" (Channel.type_ text) 0;
  check_string_opt "channel guild_id" (Channel.guild_id text) (Some "g");
  check_string_opt "channel name" (Channel.name text) (Some "general");
  check_int_opt "channel position" (Channel.position text) (Some 1);
  check_string_opt "channel parent_id" (Channel.parent_id text) (Some "p");
  check_bool "channel nsfw" (Channel.nsfw text) true;
  check_int "channel flags" (Channel.flags text) 2;
  check_int64 "channel permissions"
    (Option.get (Channel.permissions text))
    1024L;
  check_int "channel overwrites"
    (List.length (Channel.permission_overwrites text))
    1;
  let overwrite = List.hd (Channel.permission_overwrites text) in
  check_string "overwrite id" (Channel.Overwrite.id overwrite) "r";
  check_int64 "overwrite allow" (Channel.Overwrite.allow overwrite) 1024L;
  check_int64 "overwrite deny" (Channel.Overwrite.deny overwrite) 8L;
  check_that (match text with Channel.Text _ -> true | _ -> false);
  let direct =
    json
      {|{"id":"d","type":1,"recipients":[{"id":"u","username":"a"},{"bad":true}]}|}
    |> Channel.of_yojson |> ok "direct channel"
  in
  check_that
    (match direct with
    | Channel.Direct value -> List.length value.Channel.recipients = 1
    | _ -> false);
  let voice =
    json
      {|{"id":"v","type":2,"bitrate":64000,"user_limit":10,"rtc_region":"us","video_quality_mode":2}|}
    |> Channel.of_yojson |> ok "voice channel"
  in
  check_that
    (match voice with
    | Channel.Voice value ->
        value.Channel.bitrate = 64000 && value.Channel.user_limit = 10
    | _ -> false);
  check_that
    (match
       json {|{"id":"g","type":3,"recipients":[],"owner_id":"o"}|}
       |> Channel.of_yojson |> ok "group channel"
     with
    | Channel.Group value -> value.Channel.owner_id = Some "o"
    | _ -> false);
  check_that
    (match
       json {|{"id":"cat","type":4}|}
       |> Channel.of_yojson |> ok "category channel"
     with
    | Channel.Category _ -> true
    | _ -> false);
  check_that
    (match
       json {|{"id":"n","type":5,"topic":"t"}|}
       |> Channel.of_yojson |> ok "news channel"
     with
    | Channel.News value -> value.Channel.topic = Some "t"
    | _ -> false);
  let thread =
    json
      {|{"id":"t","type":11,"thread_metadata":{"archived":true,"auto_archive_duration":60,"archive_timestamp":"a","locked":true,"invitable":false,"create_timestamp":"c"},"message_count":2,"member_count":3,"total_message_sent":4,"applied_tags":["tag"],"newly_created":true,"owner_id":"o"}|}
    |> Channel.of_yojson |> ok "thread channel"
  in
  (match thread with
  | Channel.Thread value ->
      check_bool "thread archived"
        value.Channel.thread_metadata.Channel.Thread_metadata.archived true;
      check_int "thread auto_archive"
        value.Channel.thread_metadata
          .Channel.Thread_metadata.auto_archive_duration 60;
      check_bool "thread locked"
        value.Channel.thread_metadata.Channel.Thread_metadata.locked true;
      check_bool_opt "thread invitable"
        value.Channel.thread_metadata.Channel.Thread_metadata.invitable
        (Some false);
      check_int "thread message_count" value.Channel.message_count 2;
      check_int "thread member_count" value.Channel.member_count 3;
      check_int "thread total_message_sent" value.Channel.total_message_sent 4;
      check_list "thread applied_tags" value.Channel.applied_tags [ "tag" ];
      check_bool_opt "thread newly_created" value.Channel.newly_created
        (Some true)
  | _ -> check "thread variant" false);
  check_that
    (match
       json {|{"id":"s","type":13,"bitrate":1}|}
       |> Channel.of_yojson |> ok "stage channel"
     with
    | Channel.Stage value -> value.Channel.bitrate = 1
    | _ -> false);
  let forum =
    json
      {|{"id":"f","type":15,"topic":"t","available_tags":[{"id":"tag","name":"Tag","moderated":true,"emoji_id":"e","emoji_name":"n"}],"default_reaction_emoji":{"name":"x"},"default_sort_order":1,"default_forum_layout":2,"default_thread_rate_limit_per_user":3}|}
    |> Channel.of_yojson |> ok "forum channel"
  in
  (match forum with
  | Channel.Forum value ->
      check_int "forum tags" (List.length value.Channel.available_tags) 1;
      let tag = List.hd value.Channel.available_tags in
      check_string "forum tag name" (Channel.Forum_tag.name tag) "Tag";
      check_bool "forum tag moderated" (Channel.Forum_tag.moderated tag) true;
      check_string_opt "forum emoji"
        (Option.bind value.Channel.default_reaction_emoji Emoji.name)
        (Some "x")
  | _ -> check "forum variant" false);
  check_that
    (match
       json {|{"id":"m","type":16}|} |> Channel.of_yojson |> ok "media channel"
     with
    | Channel.Media _ -> true
    | _ -> false);
  check_that
    (match
       json {|{"id":"u","type":99}|}
       |> Channel.of_yojson |> ok "unknown channel"
     with
    | Channel.Unknown value -> value.Channel.type_ = 99
    | _ -> false);
  let created = Channel.create "partial" in
  check_string "created channel id" (Channel.id created) "partial";
  check_that (match created with Channel.Partial _ -> true | _ -> false);
  is_error "channel without id" (Channel.of_yojson (json {|{"type":0}|}))
  |> ignore;
  is_error "channel bad thread metadata"
    (Channel.of_yojson
       (json {|{"id":"t","type":11,"thread_metadata":{"archived":5}}|}))
  |> ignore

let channel_last_message_id = function
  | Channel.Text channel -> channel.Channel.last_message_id
  | Channel.Direct channel -> channel.Channel.last_message_id
  | Channel.Group channel -> channel.Channel.last_message_id
  | Channel.News channel -> channel.Channel.last_message_id
  | Channel.Thread channel -> channel.Channel.last_message_id
  | Channel.Forum channel -> channel.Channel.last_message_id
  | Channel.Media channel -> channel.Channel.last_message_id
  | Channel.Voice _ | Channel.Category _ | Channel.Directory _ | Channel.Stage _
  | Channel.Unknown _ | Channel.Partial _ ->
      None

let check_channel_update name text expected_field =
  let channel = json text |> Channel.of_yojson |> ok name in
  let updated = Channel.with_last_message_id channel "999" in
  check_string_opt
    (name ^ " last_message_id")
    (channel_last_message_id updated)
    (Some "999");
  check_string_opt
    (name ^ " original unchanged")
    (channel_last_message_id channel)
    (Some "old");
  expected_field updated

let test_channel_last_message_id () =
  let text =
    check_channel_update "text channel"
      {|{"id":"c","type":0,"topic":"topic","last_message_id":"old"}|}
      (fun channel ->
        match channel with
        | Channel.Text value -> value.Channel.topic
        | _ -> None)
  in
  check_string_opt "text channel keeps topic" text (Some "topic");
  let direct =
    check_channel_update "direct channel"
      {|{"id":"d","type":1,"recipients":[{"id":"u","username":"a"}],"last_message_id":"old"}|}
      (fun channel ->
        match channel with
        | Channel.Direct value -> Some (List.length value.Channel.recipients)
        | _ -> None)
  in
  check_int_opt "direct channel keeps recipients" direct (Some 1);
  let group =
    check_channel_update "group channel"
      {|{"id":"g","type":3,"recipients":[],"owner_id":"owner","last_message_id":"old"}|}
      (fun channel ->
        match channel with
        | Channel.Group value -> value.Channel.owner_id
        | _ -> None)
  in
  check_string_opt "group channel keeps owner" group (Some "owner");
  let news =
    check_channel_update "news channel"
      {|{"id":"n","type":5,"topic":"news","last_message_id":"old"}|}
      (fun channel ->
        match channel with
        | Channel.News value -> value.Channel.topic
        | _ -> None)
  in
  check_string_opt "news channel keeps topic" news (Some "news");
  let thread =
    check_channel_update "thread channel"
      {|{"id":"t","type":11,"message_count":2,"last_message_id":"old"}|}
      (fun channel ->
        match channel with
        | Channel.Thread value -> Some value.Channel.message_count
        | _ -> None)
  in
  check_int_opt "thread channel keeps message_count" thread (Some 2);
  let forum =
    check_channel_update "forum channel"
      {|{"id":"f","type":15,"available_tags":[{"id":"tag","name":"Tag"}],"last_message_id":"old"}|}
      (fun channel ->
        match channel with
        | Channel.Forum value -> Some (List.length value.Channel.available_tags)
        | _ -> None)
  in
  check_int_opt "forum channel keeps tags" forum (Some 1);
  let media =
    check_channel_update "media channel"
      {|{"id":"m","type":16,"available_tags":[{"id":"tag","name":"Tag"}],"last_message_id":"old"}|}
      (fun channel ->
        match channel with
        | Channel.Media value -> Some (List.length value.Channel.available_tags)
        | _ -> None)
  in
  check_int_opt "media channel keeps tags" media (Some 1);
  let check_unchanged name text =
    let channel = json text |> Channel.of_yojson |> ok name in
    check_bool (name ^ " unchanged")
      (Channel.equal channel (Channel.with_last_message_id channel "999"))
      true
  in
  check_unchanged "voice channel" {|{"id":"v","type":2,"bitrate":64000}|};
  check_unchanged "category channel" {|{"id":"c","type":4}|};
  check_unchanged "stage channel" {|{"id":"s","type":13,"bitrate":1}|};
  check_unchanged "unknown channel" {|{"id":"u","type":99}|};
  let partial = Channel.create "partial" in
  check_bool "partial channel unchanged"
    (Channel.equal partial (Channel.with_last_message_id partial "999"))
    true

let test_guild () =
  let guild = load "guild.json" |> Guild.of_yojson |> ok "guild" in
  check_string "guild id" (Guild.id guild) "g1";
  check_string "guild name" (Guild.name guild) "Guild";
  check_string_opt "guild icon" (Guild.icon guild) (Some "icon");
  check_string_opt "guild owner" (Guild.owner_id guild) (Some "o");
  check_bool "guild unavailable" (Guild.unavailable guild) false;
  check_int_opt "guild member_count" (Guild.member_count guild) (Some 10);
  check_int "guild channels" (List.length (Guild.channels guild)) 1;
  check_int "guild roles" (List.length (Guild.roles guild)) 1;
  check_int "guild emojis" (List.length (Guild.emojis guild)) 1;
  check_int "guild stickers" (List.length (Guild.stickers guild)) 1;
  check_int "guild members" (List.length (Guild.members guild)) 1;
  check_string_opt "guild description" (Guild.description guild) (Some "desc");
  check_list "guild features" (Guild.features guild) [ "COMMUNITY" ];
  check_string_opt "guild region" (Guild.region guild) (Some "us");
  check_string_opt "guild afk" (Guild.afk_channel_id guild) (Some "c1");
  check_int "guild afk timeout" (Guild.afk_timeout guild) 300;
  check_string_opt "guild system channel"
    (Guild.system_channel_id guild)
    (Some "c1");
  check_int "guild system flags" (Guild.system_channel_flags guild) 1;
  check_string_opt "guild rules channel"
    (Guild.rules_channel_id guild)
    (Some "c2");
  check_string_opt "guild public updates"
    (Guild.public_updates_channel_id guild)
    (Some "c3");
  check_string_opt "guild locale" (Guild.preferred_locale guild) (Some "en-US");
  check_int "guild verification" (Guild.verification_level guild) 2;
  check_int "guild notifications" (Guild.default_message_notifications guild) 1;
  check_int "guild explicit content" (Guild.explicit_content_filter guild) 2;
  check_int "guild mfa" (Guild.mfa_level guild) 1;
  check_int "guild premium tier" (Guild.premium_tier guild) 2;
  check_int_opt "guild premium count"
    (Guild.premium_subscription_count guild)
    (Some 5);
  check_int "guild nsfw level" (Guild.nsfw_level guild) 1;
  check_string_opt "guild vanity" (Guild.vanity_url_code guild) (Some "vanity");
  check_bool "guild widget" (Guild.widget_enabled guild) true;
  check_string_opt "guild widget channel"
    (Guild.widget_channel_id guild)
    (Some "c1");
  check_int_opt "guild max members" (Guild.max_members guild) (Some 100);
  check_int_opt "guild max presences" (Guild.max_presences guild) (Some 50);
  check_int_opt "guild max video"
    (Guild.max_video_channel_users guild)
    (Some 25);
  check_int_opt "guild approximate members"
    (Guild.approximate_member_count guild)
    (Some 90);
  check_int_opt "guild approximate presences"
    (Guild.approximate_presence_count guild)
    (Some 30);
  check_bool "guild premium progress"
    (Guild.premium_progress_bar_enabled guild)
    true;
  check_string_opt "guild safety alerts"
    (Guild.safety_alerts_channel_id guild)
    (Some "c4");
  check_int "guild threads" (List.length (Guild.threads guild)) 1;
  check_int "guild presences" (List.length (Guild.presences guild)) 1;
  check_int "guild scheduled events"
    (List.length (Guild.scheduled_events guild))
    1;
  check_string_opt "guild event location"
    (Option.bind
       (Guild_scheduled_event.entity_metadata
          (List.hd (Guild.scheduled_events guild)))
       (fun value -> value.Guild_scheduled_event.location))
    (Some "here");
  check_int "guild stage instances"
    (List.length (Guild.stage_instances guild))
    1;
  let welcome = Option.get (Guild.welcome_screen guild) in
  check_string_opt "guild welcome description"
    (Welcome_screen.description welcome)
    (Some "welcome");
  check_int "guild welcome channels"
    (List.length (Welcome_screen.welcome_channels welcome))
    1;
  let with_emojis = Guild.with_emojis guild [] in
  check_int "guild with_emojis" (List.length (Guild.emojis with_emojis)) 0;
  let with_stickers = Guild.with_stickers guild [] in
  check_int "guild with_stickers" (List.length (Guild.stickers with_stickers)) 0

let test_malformed_guild () =
  let guild =
    load "guild_malformed.json" |> Guild.of_yojson |> ok "malformed guild"
  in
  check_int "malformed channels" (List.length (Guild.channels guild)) 1;
  check_int "malformed roles" (List.length (Guild.roles guild)) 0;
  check_int "malformed emojis" (List.length (Guild.emojis guild)) 1;
  check_int "malformed members" (List.length (Guild.members guild)) 1;
  check_int "malformed stickers" (List.length (Guild.stickers guild)) 1;
  check_int "malformed presences" (List.length (Guild.presences guild)) 2;
  check_int "malformed presence activities"
    (List.length (Presence.activities (List.hd (Guild.presences guild))))
    1;
  check_int "malformed scheduled events"
    (List.length (Guild.scheduled_events guild))
    1;
  check_int "malformed stage instances"
    (List.length (Guild.stage_instances guild))
    1;
  check_none "malformed welcome screen" (Guild.welcome_screen guild);
  is_error "guild without id" (Guild.of_yojson (json {|{"name":"x"}|}))
  |> ignore

let test_guild_merge () =
  let guild = load "guild.json" |> Guild.of_yojson |> ok "guild" in
  let update = load "guild_update.json" in
  let merged = Guild.merge guild update |> ok "merged guild" in
  check_string "merge name" (Guild.name merged) "Renamed";
  check_string "merge id" (Guild.id merged) "g1";
  check_none "merge description cleared" (Guild.description merged);
  check_list "merge features replaced" (Guild.features merged) [];
  check_none "merge member_count cleared" (Guild.member_count merged);
  check_int "merge channels preserved" (List.length (Guild.channels merged)) 1;
  check_int "merge emojis preserved" (List.length (Guild.emojis merged)) 1;
  check_int "merge roles preserved" (List.length (Guild.roles merged)) 1;
  check_some "merge welcome screen preserved" (Guild.welcome_screen merged);
  let unchanged = Guild.merge guild (json {|{}|}) |> ok "unchanged guild" in
  check_string "merge unchanged name" (Guild.name unchanged) (Guild.name guild);
  check_string "merge unchanged id" (Guild.id unchanged) (Guild.id guild);
  check_int "merge unchanged channels"
    (List.length (Guild.channels unchanged))
    (List.length (Guild.channels guild));
  check_bool "merge unchanged widgets"
    (Guild.widget_enabled unchanged)
    (Guild.widget_enabled guild);
  is_error "merge invalid name" (Guild.merge guild (json {|{"name":5}|}))
  |> ignore

let test_guild_preview () =
  let preview =
    json
      {|{"id":"g","name":"G","icon":"i","splash":"s","discovery_splash":"d","emojis":[{"id":"e","name":"n"},{"id":5,"name":"bad"}],"features":["A"],"approximate_member_count":10,"approximate_presence_count":5,"description":"d","stickers":[{"id":"s","name":"n"},{"name":"bad"}]}|}
    |> Guild_preview.of_yojson |> ok "guild preview"
  in
  check_string "preview id" (Guild_preview.id preview) "g";
  check_string "preview name" (Guild_preview.name preview) "G";
  check_string_opt "preview icon" (Guild_preview.icon preview) (Some "i");
  check_int "preview emojis" (List.length (Guild_preview.emojis preview)) 1;
  check_list "preview features" (Guild_preview.features preview) [ "A" ];
  check_int "preview members"
    (Guild_preview.approximate_member_count preview)
    10;
  check_int "preview presences"
    (Guild_preview.approximate_presence_count preview)
    5;
  check_int "preview stickers" (List.length (Guild_preview.stickers preview)) 1

let test_guild_template () =
  let template =
    json
      {|{"code":"t","name":"T","description":"d","usage_count":3,"creator_id":"u","creator":{"id":"u","username":"a"},"created_at":"created","updated_at":"updated","source_guild_id":"g","serialized_source_guild":{"id":"g","name":"G"},"is_dirty":true}|}
    |> Guild_template.of_yojson |> ok "guild template"
  in
  check_string "template code" (Guild_template.code template) "t";
  check_string "template name" (Guild_template.name template) "T";
  check_int "template usage" (Guild_template.usage_count template) 3;
  check_string "template creator"
    (User.id (Guild_template.creator template))
    "u";
  check_string "template created" (Guild_template.created_at template) "created";
  check_string "template source guild"
    (Guild_template.source_guild_id template)
    "g";
  check_string "template serialized guild"
    (Guild.id (Guild_template.serialized_source_guild template))
    "g";
  check_bool_opt "template is_dirty"
    (Guild_template.is_dirty template)
    (Some true);
  is_error "template without creator"
    (Guild_template.of_yojson
       (json
          {|{"code":"t","name":"T","creator_id":"u","source_guild_id":"g","serialized_source_guild":{"id":"g","name":"G"}}|}))
  |> ignore

let test_guild_onboarding () =
  let onboarding =
    json
      {|{"guild_id":"g","prompts":[{"id":"p","type":0,"title":"Prompt","single_select":true,"required":true,"in_onboarding":true,"options":[{"id":"o","channel_ids":["c",1],"role_ids":["r"],"emoji":{"name":"x"},"title":"Option","description":"d"},{"id":"o2","title":"No emoji"}]}],"default_channel_ids":["c"],"enabled":true,"mode":1}|}
    |> Guild_onboarding.of_yojson |> ok "guild onboarding"
  in
  check_string "onboarding guild" (Guild_onboarding.guild_id onboarding) "g";
  check_int "onboarding prompts"
    (List.length (Guild_onboarding.prompts onboarding))
    1;
  let prompt = List.hd (Guild_onboarding.prompts onboarding) in
  check_string "prompt id" prompt.Guild_onboarding.id "p";
  check_string "prompt title" prompt.Guild_onboarding.title "Prompt";
  check_bool "prompt single_select" prompt.Guild_onboarding.single_select true;
  check_int "prompt options" (List.length prompt.Guild_onboarding.options) 2;
  let option = List.hd prompt.Guild_onboarding.options in
  check_list "option channels" option.Guild_onboarding.channel_ids [ "c" ];
  check_string_opt "option emoji"
    (Option.bind option.Guild_onboarding.emoji Emoji.name)
    (Some "x");
  check_list "onboarding default channels"
    (Guild_onboarding.default_channel_ids onboarding)
    [ "c" ];
  check_bool "onboarding enabled" (Guild_onboarding.enabled onboarding) true;
  check_int "onboarding mode" (Guild_onboarding.mode onboarding) 1;
  is_error "onboarding without guild"
    (Guild_onboarding.of_yojson (json {|{"prompts":[]}|}))
  |> ignore

let test_integration () =
  let integration =
    json
      {|{"id":"i","name":"I","type":"discord","enabled":true,"syncing":false,"role_id":"r","enable_emoticons":true,"expire_behavior":1,"expire_grace_period":2,"user":{"id":"u","username":"a"},"account":{"id":"a","name":"A"},"synced_at":"s","subscriber_count":3,"revoked":false,"application":{"id":"app","name":"App","icon":"i","description":"d","bot":{"id":"b","username":"bot"}},"scopes":["bot"],"guild_id":"g"}|}
    |> Integration.of_yojson |> ok "integration"
  in
  check_string "integration id" (Integration.id integration) "i";
  check_string "integration name" (Integration.name integration) "I";
  check_string "integration type" (Integration.type_ integration) "discord";
  check_bool "integration enabled" (Integration.enabled integration) true;
  check_bool_opt "integration syncing"
    (Integration.syncing integration)
    (Some false);
  check_string_opt "integration role"
    (Integration.role_id integration)
    (Some "r");
  check_bool_opt "integration emoticons"
    (Integration.enable_emoticons integration)
    (Some true);
  check_int "integration expire" (Integration.expire_behavior integration) 1;
  check_int "integration grace" (Integration.expire_grace_period integration) 2;
  check_string "integration user"
    (User.id (Option.get (Integration.user integration)))
    "u";
  check_string "integration account"
    (Integration.account integration).Integration.name "A";
  check_int_opt "integration subscribers"
    (Integration.subscriber_count integration)
    (Some 3);
  check_bool_opt "integration revoked"
    (Integration.revoked integration)
    (Some false);
  let application = Option.get (Integration.application integration) in
  check_string "integration application" application.Integration.name "App";
  check_string "integration bot"
    (User.id (Option.get application.Integration.bot))
    "b";
  check_list "integration scopes" (Integration.scopes integration) [ "bot" ];
  check_string_opt "integration guild"
    (Integration.guild_id integration)
    (Some "g");
  let minimal =
    json {|{"id":"i","name":"I"}|}
    |> Integration.of_yojson |> ok "minimal integration"
  in
  check_string "minimal integration type" (Integration.type_ minimal) "";
  check_string "minimal integration account"
    (Integration.account minimal).Integration.id ""

let test_widget () =
  let widget =
    json
      {|{"id":"w","name":"W","instant_invite":"invite","channels":[{"id":"c","type":0},{"bad":true}],"members":[{"id":"u","username":"a","status":"online","activity":{"name":"Game","type":0}},{"id":"u2","username":"b","activity":{"type":0}}],"presence_count":2}|}
    |> Widget.of_yojson |> ok "widget"
  in
  check_string "widget id" (Widget.id widget) "w";
  check_string "widget name" (Widget.name widget) "W";
  check_string_opt "widget invite"
    (Widget.instant_invite widget)
    (Some "invite");
  check_int "widget channels" (List.length (Widget.channels widget)) 1;
  check_int "widget members" (List.length (Widget.members widget)) 2;
  let member = List.hd (Widget.members widget) in
  check_string "widget member id" member.Widget.id "u";
  check_string "widget member username" member.Widget.username "a";
  check_string "widget member status" member.Widget.status "online";
  check_some "widget member activity" member.Widget.activity;
  check_none "widget member bad activity"
    (List.nth (Widget.members widget) 1).Widget.activity;
  check_int "widget presence_count" (Widget.presence_count widget) 2

let test_widget_settings () =
  let settings =
    json {|{"enabled":true,"channel_id":"c"}|}
    |> Widget.settings_of_yojson |> ok "widget settings"
  in
  check_bool "settings enabled" (Widget.settings_enabled settings) true;
  check_string_opt "settings channel"
    (Widget.settings_channel_id settings)
    (Some "c");
  let default_settings =
    json {|{}|} |> Widget.settings_of_yojson |> ok "default widget settings"
  in
  check_bool "default settings enabled"
    (Widget.settings_enabled default_settings)
    false;
  check_none "default settings channel"
    (Widget.settings_channel_id default_settings)

let test_member_verification () =
  let verification =
    load "member_verification.json"
    |> Guild.member_verification_of_yojson |> ok "member verification"
  in
  check_bool "verification enabled"
    (Guild.member_verification_enabled verification)
    true;
  check_string_opt "verification description"
    (Guild.member_verification_description verification)
    (Some "Read the rules");
  check_string_opt "verification version"
    (Guild.member_verification_version verification)
    (Some "v1");
  let fields = Guild.member_verification_form_fields verification in
  check_int "verification fields" (List.length fields) 2;
  let field = List.hd fields in
  check_int "verification field type" field.Guild.field_type 1;
  check_bool "verification field required" field.Guild.required true;
  check_string_opt "verification field placeholder" field.Guild.placeholder
    (Some "Agree");
  let choice = List.hd field.Guild.choices in
  check_string "verification choice label" choice.Guild.choice_label "I agree";
  check_string "verification choice value" choice.Guild.choice_value "agree";
  let second = List.nth fields 1 in
  check_int "verification second choices" (List.length second.Guild.choices) 0;
  is_error "verification field without label"
    (Guild.member_verification_of_yojson
       (json {|{"enabled":true,"form_fields":[{"field_type":1}]}|}))
  |> ignore

let test_guild_vanity_and_regions () =
  let vanity =
    json {|{"code":"vanity","uses":4}|} |> Guild.vanity_of_yojson |> ok "vanity"
  in
  check_string_opt "vanity code" (Guild.vanity_code vanity) (Some "vanity");
  check_int "vanity uses" (Guild.vanity_uses vanity) 4;
  let no_vanity =
    json {|{"code":null}|} |> Guild.vanity_of_yojson |> ok "no vanity"
  in
  check_none "no vanity code" (Guild.vanity_code no_vanity);
  check_int "no vanity uses" (Guild.vanity_uses no_vanity) 0;
  let region =
    json
      {|{"id":"r","name":"R","optimal":true,"deprecated":false,"custom":true}|}
    |> Guild.voice_region_of_yojson |> ok "region"
  in
  check_string "region id" (Guild.region_id region) "r";
  check_bool "region optimal" (Guild.region_optimal region) true;
  check_bool "region custom" (Guild.region_custom region) true;
  is_error "region without id"
    (Guild.voice_region_of_yojson (json {|{"name":"R"}|}))
  |> ignore

let test_welcome_and_ban () =
  let welcome =
    json
      {|{"description":"d","welcome_channels":[{"channel_id":"c","description":"x","emoji_id":"e","emoji_name":"n"}]}|}
    |> Welcome_screen.of_yojson |> ok "welcome"
  in
  check_string_opt "welcome description"
    (Welcome_screen.description welcome)
    (Some "d");
  let channel = List.hd (Welcome_screen.welcome_channels welcome) in
  check_string "welcome channel" channel.Welcome_screen.channel_id "c";
  check_string_opt "welcome emoji id" channel.Welcome_screen.emoji_id (Some "e");
  let ban =
    json {|{"user":{"id":"u","username":"a"},"reason":"why"}|}
    |> Guild_ban.of_yojson |> ok "ban"
  in
  check_string "ban user" (User.id (Guild_ban.user ban)) "u";
  check_string_opt "ban reason" (Guild_ban.reason ban) (Some "why")

let test_guild_admin_decoders () =
  let channels =
    json
      {|[{"id":"c1","type":0,"guild_id":"g","name":"text","position":1,"permission_overwrites":[{"id":"o","type":0,"allow":"1024","deny":"0"}]},{"id":"c2","type":2,"guild_id":"g","name":"voice","bitrate":64000,"user_limit":5}]|}
    |> Yojson.Safe.Util.to_list
    |> List.map (fun item -> Channel.of_yojson item |> ok "channel list item")
  in
  check_int "channel list count" (List.length channels) 2;
  let text = List.hd channels in
  check_string "channel list text id" (Channel.id text) "c1";
  check_int "channel list text type" (Channel.type_ text) 0;
  check_int "channel list overwrite count"
    (List.length (Channel.permission_overwrites text))
    1;
  let voice = List.nth channels 1 in
  check_string "channel list voice id" (Channel.id voice) "c2";
  check_int "channel list voice type" (Channel.type_ voice) 2;
  let roles =
    json
      {|[{"id":"r1","name":"Admin","permissions":"8","color":0,"position":0},{"id":"r2","name":"Member","permissions":"1024","color":255,"position":1}]|}
    |> Yojson.Safe.Util.to_list
    |> List.map (fun item -> Role.of_yojson item |> ok "role list item")
  in
  check_int "role list count" (List.length roles) 2;
  let admin = List.hd roles in
  check_int64 "role list permissions" (Role.permissions admin) 8L;
  let member_role = List.nth roles 1 in
  check_int "role list color" (Role.color member_role) 255;
  check_string "role list name" (Role.name member_role) "Member";
  let members =
    json
      {|[{"user":{"id":"u1","username":"a"},"roles":["r1"],"joined_at":"2026-01-01","deaf":false,"mute":true},{"user":{"id":"u2","username":"b"},"roles":[],"joined_at":"2026-01-02"}]|}
    |> Yojson.Safe.Util.to_list
    |> List.map (fun item -> Member.of_yojson item |> ok "member list item")
  in
  check_int "member list count" (List.length members) 2;
  let first_member = List.hd members in
  check_string "member list user" (User.id (Member.user first_member)) "u1";
  check_list "member list roles" (Member.roles first_member) [ "r1" ];
  check_bool "member list mute" (Member.mute first_member) true;
  check_list "member list empty roles" (Member.roles (List.nth members 1)) [];
  let bans =
    json
      {|[{"user":{"id":"u1","username":"a"},"reason":"spam"},{"user":{"id":"u2","username":"b"}}]|}
    |> Yojson.Safe.Util.to_list
    |> List.map (fun item -> Guild_ban.of_yojson item |> ok "ban list item")
  in
  check_int "ban list count" (List.length bans) 2;
  let first_ban = List.hd bans in
  check_string "ban list user" (User.id (Guild_ban.user first_ban)) "u1";
  check_string_opt "ban list reason" (Guild_ban.reason first_ban) (Some "spam");
  check_none "ban list no reason" (Guild_ban.reason (List.nth bans 1));
  let voice_state =
    json
      {|{"guild_id":"g","channel_id":"c","user_id":"u","session_id":"s","deaf":false,"mute":true,"self_stream":true,"suppress":false}|}
    |> Voice_state.of_yojson |> ok "voice state"
  in
  check_string "voice state user" (Voice_state.user_id voice_state) "u";
  check_string_opt "voice state channel"
    (Voice_state.channel_id voice_state)
    (Some "c");
  check_string "voice state session" (Voice_state.session_id voice_state) "s";
  check_bool_opt "voice state mute" (Voice_state.mute voice_state) (Some true);
  check_bool_opt "voice state stream"
    (Voice_state.self_stream voice_state)
    (Some true)

let test_thread_member () =
  let thread_member =
    json
      {|{"id":"t","user_id":"u","join_timestamp":"join","flags":1,"member":{"user":{"id":"u","username":"a"},"nick":"n"}}|}
    |> Thread_member.of_yojson |> ok "thread member"
  in
  check_string_opt "thread member id"
    (Thread_member.id thread_member)
    (Some "t");
  check_string_opt "thread member user_id"
    (Thread_member.user_id thread_member)
    (Some "u");
  check_string "thread member join"
    (Thread_member.join_timestamp thread_member)
    "join";
  check_int "thread member flags" (Thread_member.flags thread_member) 1;
  check_some "thread member member" (Thread_member.member thread_member);
  let minimal =
    json {|{}|} |> Thread_member.of_yojson |> ok "minimal thread member"
  in
  check_none "minimal thread member id" (Thread_member.id minimal);
  check_string "minimal thread member join"
    (Thread_member.join_timestamp minimal)
    ""

let test_small_models () =
  let activity =
    json {|{"type":1,"party_id":"p"}|}
    |> Message_activity.of_yojson |> ok "message activity"
  in
  check_int "message activity type" (Message_activity.type_ activity) 1;
  check_string_opt "message activity party"
    (Message_activity.party_id activity)
    (Some "p");
  let subscription_data =
    json
      {|{"role_subscription_listing_id":"l","tier_name":"t","total_months_subscribed":2,"is_renewal":true}|}
    |> Role_subscription_data.of_yojson |> ok "role subscription"
  in
  check_string "role subscription listing"
    (Role_subscription_data.role_subscription_listing_id subscription_data)
    "l";
  check_string "role subscription tier"
    (Role_subscription_data.tier_name subscription_data)
    "t";
  check_int "role subscription months"
    (Role_subscription_data.total_months_subscribed subscription_data)
    2;
  check_bool "role subscription renewal"
    (Role_subscription_data.is_renewal subscription_data)
    true

let test_poll () =
  let poll =
    json
      {|{"question":{"text":"Q","emoji":{"name":"x"}},"answers":[{"answer_id":1,"poll_media":{"text":"A"}},{"answer_id":2,"poll_media":{"emoji":{"name":"y"}}}],"expiry":"e","allow_multiselect":true,"layout_type":1,"results":{"is_finalized":true,"answer_counts":[{"id":1,"count":2,"me_voted":true}]}}|}
    |> Poll.of_yojson |> ok "poll"
  in
  check_string_opt "poll question text"
    (Poll.Media.text (Poll.question poll))
    (Some "Q");
  check_int "poll answers" (List.length (Poll.answers poll)) 2;
  check_int "poll answer id"
    (Poll.Answer.answer_id (List.hd (Poll.answers poll)))
    1;
  check_string_opt "poll answer text"
    (Poll.Media.text (Poll.Answer.media (List.hd (Poll.answers poll))))
    (Some "A");
  check_string_opt "poll expiry" (Poll.expiry poll) (Some "e");
  check_bool "poll multiselect" (Poll.allow_multiselect poll) true;
  check_int "poll layout" (Poll.layout_type poll) 1;
  let result = Option.get (Poll.results poll) in
  check_bool "poll finalized" (Poll.Result.is_finalized result) true;
  let count = List.hd (Poll.Result.answer_counts result) in
  check_int "poll count" (Poll.Answer_count.count count) 2;
  check_bool "poll me_voted" (Poll.Answer_count.me_voted count) true;
  is_error "poll without question" (Poll.of_yojson (json {|{"answers":[]}|}))
  |> ignore

let test_reaction () =
  let reaction =
    json
      {|{"emoji":{"id":"e","name":"n"},"count":3,"me":true,"count_details":{"burst":1,"normal":2},"burst_colors":["#fff"],"me_burst":true}|}
    |> Reaction.of_yojson ~channel_id:"c" ~message_id:"m"
    |> ok "reaction"
  in
  check_string "reaction channel" (Reaction.channel_id reaction) "c";
  check_string "reaction message" (Reaction.message_id reaction) "m";
  check_string "reaction identifier" (Reaction.emoji_identifier reaction) "n:e";
  check_int "reaction count" (Reaction.count reaction) 3;
  check_bool "reaction me" (Reaction.me reaction) true;
  check_int "reaction burst"
    (Reaction.Count_details.burst (Reaction.count_details reaction))
    1;
  check_int "reaction normal"
    (Reaction.Count_details.normal (Reaction.count_details reaction))
    2;
  check_list "reaction colors" (Reaction.burst_colors reaction) [ "#fff" ];
  check_bool "reaction me_burst" (Reaction.me_burst reaction) true;
  let minimal =
    json {|{"emoji":{"name":"n"},"count":1}|}
    |> Reaction.of_yojson ~channel_id:"c" ~message_id:"m"
    |> ok "minimal reaction"
  in
  check_bool "minimal reaction me" (Reaction.me minimal) false;
  check_int "minimal reaction burst"
    (Reaction.Count_details.burst (Reaction.count_details minimal))
    0;
  is_error "reaction without count"
    (Reaction.of_yojson ~channel_id:"c" ~message_id:"m"
       (json {|{"emoji":{"name":"n"}}|}))
  |> ignore

let test_application () =
  let application =
    json
      {|{"id":"1","name":"App","bot_public":true,"bot_require_code_grant":false,"bot":{"id":"2","username":"bot"},"owner":{"id":"3","username":"owner"},"team":{"icon":null,"id":"4","name":"Team","owner_user_id":"3","members":[{"membership_state":2,"team_id":"4","role":"admin","user":{"id":"3","username":"owner"}}]},"flags":8192,"tags":["utility"],"install_params":{"scopes":["bot","applications.commands"],"permissions":"2048"}}|}
    |> Application.of_yojson |> ok "application"
  in
  check_string "application bot"
    (Application.bot application |> Option.get |> User.id)
    "2";
  check_string "application owner"
    (Application.owner application |> Option.get |> User.id)
    "3";
  let team = Application.team application |> Option.get in
  check_string "application team" (Team.name team) "Team";
  let member = Team.members team |> List.hd in
  check_int "application team member state"
    (Team.Member.membership_state member)
    2;
  check_string "application team member role" (Team.Member.role member) "admin";
  check_string "application team member user"
    (Team.Member.user member |> User.id)
    "3";
  check_int "application flags" (Application.flags application) 8192;
  check_list "application tags" (Application.tags application) [ "utility" ];
  let params = Application.install_params application |> Option.get in
  check_list "application install scopes"
    (Application.Install_params.scopes params)
    [ "bot"; "applications.commands" ];
  check_int64 "application install permissions"
    (Application.Install_params.permissions params)
    2048L;
  let roundtrip =
    Application.Install_params.to_yojson params
    |> Application.Install_params.of_yojson
    |> ok "serialized install params"
  in
  check_that (Application.Install_params.equal params roundtrip);
  is_error "application without id"
    (Application.of_yojson (json {|{"name":"x"}|}))
  |> ignore

let test_application_emoji () =
  let emoji =
    json
      {|{"id":"1","name":"LUL","roles":[],"user":{"id":"2","username":"uploader"},"require_colons":true,"managed":false,"animated":true}|}
    |> Application_emoji.of_yojson |> ok "application emoji"
  in
  let value = Application_emoji.emoji emoji in
  check_string_opt "application emoji name" (Emoji.name value) (Some "LUL");
  check_bool "application emoji animated" (Emoji.animated value) true;
  check_string "application emoji uploader"
    (Application_emoji.user emoji |> Option.get |> User.id)
    "2"

let test_sku () =
  let sku =
    json
      {|{"id":"1","type":5,"application_id":"2","name":"Premium","slug":"premium","flags":128}|}
    |> Sku.of_yojson |> ok "sku"
  in
  check_int "sku type" (Sku.type_ sku) 5;
  check_string "sku slug" (Sku.slug sku) "premium";
  check_int "sku flags" (Sku.flags sku) 128;
  is_error "sku without id" (Sku.of_yojson (json {|{"name":"x"}|})) |> ignore

let test_role_connection_metadata () =
  let metadata =
    json
      {|{"type":7,"key":"is_verified","name":"Verified","description":"Whether verified","name_localizations":{"fr":"Vérifié"},"description_localizations":{"fr":"Si vérifié"}}|}
    |> Application_role_connection.of_yojson
    |> ok "role connection metadata"
  in
  check_that
    (Application_role_connection.type_ metadata
    = Application_role_connection.Boolean_equal);
  check_string_opt "metadata name localization"
    (List.assoc_opt "fr"
       (Application_role_connection.name_localizations metadata))
    (Some "Vérifié");
  let roundtrip =
    Application_role_connection.to_yojson metadata
    |> Application_role_connection.of_yojson
    |> ok "serialized role connection metadata"
  in
  check_that (Application_role_connection.equal metadata roundtrip);
  let description_only =
    Application_role_connection.make
      ~type_:Application_role_connection.Boolean_equal ~key:"verified"
      ~name:"Verified" ~description:"Whether verified"
      ~description_localizations:[ ("fr", "Si vérifié") ]
      ()
    |> Application_role_connection.to_yojson
  in
  check_string_opt "metadata description localization serialized"
    Yojson.Safe.Util.(
      description_only
      |> member "description_localizations"
      |> member "fr" |> to_string_option)
    (Some "Si vérifié");
  let unknown =
    json {|{"type":99,"key":"custom","name":"Custom","description":"x"}|}
    |> Application_role_connection.of_yojson |> ok "unknown metadata"
  in
  check_that
    (Application_role_connection.type_ unknown
    = Application_role_connection.Unknown 99)

let test_oauth2_authorization () =
  let authorization =
    json
      {|{"application":{"id":"1","name":"App"},"scopes":["identify","guilds"],"expires":"2026-01-01T00:00:00+00:00","user":{"id":"2","username":"user"}}|}
    |> Oauth2.Authorization.of_yojson |> ok "authorization"
  in
  check_string "authorization application"
    (Oauth2.Authorization.application authorization |> Application.id)
    "1";
  check_list "authorization scopes"
    (Oauth2.Authorization.scopes authorization)
    [ "identify"; "guilds" ];
  check_string "authorization user"
    (Oauth2.Authorization.user authorization |> Option.get |> User.id)
    "2";
  let without_user =
    json
      {|{"application":{"id":"1","name":"App"},"scopes":[],"expires":"2026-01-01T00:00:00+00:00"}|}
    |> Oauth2.Authorization.of_yojson
    |> ok "authorization without user"
  in
  check_none "authorization without user"
    (Oauth2.Authorization.user without_user);
  is_error "authorization without application"
    (Oauth2.Authorization.of_yojson
       (json {|{"scopes":[],"expires":"2026-01-01T00:00:00+00:00"}|}))
  |> ignore

let test_user_guilds_and_member () =
  let guild =
    json
      {|{"id":"1","name":"Guild","owner":true,"permissions":"8","features":["COMMUNITY"],"approximate_member_count":10,"approximate_presence_count":2}|}
    |> User.Guild.of_yojson |> ok "user guild"
  in
  check_bool "user guild owner" (User.Guild.owner guild) true;
  check_bool "user guild permissions"
    (Permission.has (User.Guild.permissions guild) Permission.administrator)
    true;
  check_int_opt "user guild member count"
    (User.Guild.approximate_member_count guild)
    (Some 10);
  let member =
    json
      {|{"nick":"nick","roles":["1","2"],"joined_at":"2026-01-01T00:00:00+00:00","deaf":false,"mute":true,"pending":false,"communication_disabled_until":"2026-01-02T00:00:00+00:00"}|}
    |> User.Guild_member.of_yojson |> ok "guild member"
  in
  check_string_opt "guild member nick"
    (User.Guild_member.nick member)
    (Some "nick");
  check_list "guild member roles" (User.Guild_member.roles member) [ "1"; "2" ];
  check_bool "guild member mute" (User.Guild_member.mute member) true;
  check_bool "guild member deaf" (User.Guild_member.deaf member) false;
  check_string_opt "guild member timeout"
    (User.Guild_member.communication_disabled_until member)
    (Some "2026-01-02T00:00:00+00:00")

let () =
  test_permission ();
  test_intent ();
  test_user ();
  test_attachment ();
  test_embed ();
  test_emoji ();
  test_role ();
  test_member ();
  test_presence ();
  test_sticker ();
  test_invite ();
  test_webhook ();
  test_audit_log ();
  test_auto_moderation ();
  test_scheduled_event ();
  test_stage_instance ();
  test_soundboard ();
  test_entitlement ();
  test_subscription ();
  test_channel_variants ();
  test_channel_last_message_id ();
  test_guild ();
  test_malformed_guild ();
  test_guild_merge ();
  test_guild_preview ();
  test_guild_template ();
  test_guild_onboarding ();
  test_integration ();
  test_widget ();
  test_widget_settings ();
  test_member_verification ();
  test_guild_vanity_and_regions ();
  test_welcome_and_ban ();
  test_guild_admin_decoders ();
  test_thread_member ();
  test_small_models ();
  test_poll ();
  test_reaction ();
  test_application ();
  test_application_emoji ();
  test_sku ();
  test_role_connection_metadata ();
  test_oauth2_authorization ();
  test_user_guilds_and_member ();
  finish ()
