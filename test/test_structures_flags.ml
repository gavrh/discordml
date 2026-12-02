open Discord
open Test_util

let test_flags () =
  let staff_and_bot = Flags.User.staff lor Flags.User.verified_bot in
  let flags = Flags.User.of_int staff_and_bot in
  check_int "user flags value" (Flags.User.to_int flags) staff_and_bot;
  check_bool "user flags has staff" (Flags.User.has flags Flags.User.staff) true;
  check_bool "user flags has_any"
    (Flags.User.has_any flags (Flags.User.partner lor Flags.User.verified_bot))
    true;
  check_bool "user flags has_all"
    (Flags.User.has_all flags (Flags.User.staff lor Flags.User.verified_bot))
    true;
  check_bool "user flags has_all missing"
    (Flags.User.has_all flags (Flags.User.staff lor Flags.User.partner))
    false;
  check_string "user flags show" (Flags.User.show flags)
    (string_of_int staff_and_bot);
  check_bool "guild member flags"
    (Flags.Guild_member.has_all
       (Flags.Guild_member.did_rejoin lor Flags.Guild_member.is_guest)
       Flags.Guild_member.is_guest)
    true;
  check_bool "role flags"
    (Flags.Role.has Flags.Role.in_prompt Flags.Role.in_prompt)
    true;
  check_bool "message flags"
    (Flags.Message.has_all
       (Flags.Message.crossposted lor Flags.Message.has_thread)
       Flags.Message.has_thread)
    true;
  check_bool "channel flags"
    (Flags.Channel.has Flags.Channel.require_tag Flags.Channel.require_tag)
    true;
  check_bool "attachment flags"
    (Flags.Attachment.has Flags.Attachment.is_spoiler
       Flags.Attachment.is_spoiler)
    true;
  check_bool "application flags"
    (Flags.Application.has Flags.Application.gateway_message_content
       Flags.Application.gateway_message_content)
    true;
  check_bool "sku flags"
    (Flags.Sku.has_any
       (Flags.Sku.available lor Flags.Sku.user_subscription)
       Flags.Sku.user_subscription)
    true;
  check_bool "system channel flags"
    (Flags.System_channel.has_all
       (Flags.System_channel.suppress_join_notifications
      lor Flags.System_channel.suppress_premium_subscriptions)
       (Flags.System_channel.suppress_join_notifications
      lor Flags.System_channel.suppress_premium_subscriptions))
    true;
  check_bool "thread member flags"
    (Flags.Thread_member.has Flags.Thread_member.all_messages
       Flags.Thread_member.all_messages)
    true;
  check_bool "invite flags"
    (Flags.Invite.has Flags.Invite.guest Flags.Invite.guest)
    true;
  check_bool "activity flags"
    (Flags.Activity.has_all
       (Flags.Activity.join lor Flags.Activity.spectate)
       Flags.Activity.spectate)
    true

let test_enums () =
  check_int "channel type directory"
    (Enums.Channel_type.to_int (Enums.Channel_type.of_int 14))
    14;
  check_bool "channel type media"
    (Enums.Channel_type.equal
       (Enums.Channel_type.of_int 16)
       Enums.Channel_type.Guild_media)
    true;
  check_int "component type container"
    (Enums.Component_type.to_int (Enums.Component_type.of_int 17))
    17;
  check_int "component type unknown"
    (Enums.Component_type.to_int (Enums.Component_type.of_int 99))
    99;
  check_int "sticker type guild"
    (Enums.Sticker_type.to_int (Enums.Sticker_type.of_int 2))
    2;
  check_int "sticker format gif"
    (Enums.Sticker_format.to_int (Enums.Sticker_format.of_int 4))
    4;
  check_int "invite type group dm"
    (Enums.Invite_type.to_int (Enums.Invite_type.of_int 1))
    1;
  check_int "activity type watching"
    (Enums.Activity_type.to_int (Enums.Activity_type.of_int 3))
    3;
  check_int "callback type modal"
    (Enums.Interaction_callback_type.to_int
       (Enums.Interaction_callback_type.of_int 9))
    9

let test_guild_fields () =
  let guild =
    json
      {|{"id":"g","name":"Guild","large":true,"application_id":"app","joined_at":"2026-01-01T00:00:00+00:00","max_stage_video_channel_users":50,"incidents_data":{"invites_disabled_until":"a","dms_disabled_until":"b","dm_spam_detected_at":"c","raid_detected_at":"d"}}|}
    |> Guild.of_yojson |> ok "guild fields"
  in
  check_bool "guild large" (Guild.large guild) true;
  check_string_opt "guild application_id"
    (Guild.application_id guild)
    (Some "app");
  check_string_opt "guild joined_timestamp"
    (Guild.joined_timestamp guild)
    (Some "2026-01-01T00:00:00+00:00");
  check_int_opt "guild max stage video users"
    (Guild.max_stage_video_channel_users guild)
    (Some 50);
  let incidents = Option.get (Guild.incidents_data guild) in
  check_string_opt "guild invites disabled"
    (Guild.Incidents_data.invites_disabled_until incidents)
    (Some "a");
  check_string_opt "guild dms disabled"
    (Guild.Incidents_data.dms_disabled_until incidents)
    (Some "b");
  check_string_opt "guild dm spam detected"
    (Guild.Incidents_data.dm_spam_detected_at incidents)
    (Some "c");
  check_string_opt "guild raid detected"
    (Guild.Incidents_data.raid_detected_at incidents)
    (Some "d")

let test_member_flags () =
  let member =
    json {|{"user":{"id":"u","username":"a"},"flags":3}|}
    |> Member.of_yojson |> ok "member flags"
  in
  check_int "member flags" (Member.flags member) 3;
  check_bool "member flags has_all"
    (Flags.Guild_member.has_all (Member.flags member)
       (Flags.Guild_member.did_rejoin
      lor Flags.Guild_member.completed_onboarding))
    true

let test_role_tags () =
  let role =
    json
      {|{"id":"r","name":"Role","flags":1,"tags":{"bot_id":"b","integration_id":"i","premium_subscriber":null,"subscription_listing_id":"s","available_for_purchase":true,"guild_connections":null}}|}
    |> Role.of_yojson |> ok "role tags"
  in
  check_int "role flags" (Role.flags role) 1;
  let tags = Option.get (Role.tags role) in
  check_string_opt "role tag bot_id" (Role.Tags.bot_id tags) (Some "b");
  check_string_opt "role tag integration_id"
    (Role.Tags.integration_id tags)
    (Some "i");
  check_bool "role tag premium_subscriber"
    (Role.Tags.premium_subscriber tags)
    false;
  check_string_opt "role tag subscription_listing_id"
    (Role.Tags.subscription_listing_id tags)
    (Some "s");
  check_bool "role tag available_for_purchase"
    (Role.Tags.available_for_purchase tags)
    true;
  check_bool "role tag guild_connections"
    (Role.Tags.guild_connections tags)
    false;
  is_error "role malformed tags"
    (Role.of_yojson (json {|{"id":"r","name":"Role","tags":"oops"}|}))
  |> ignore

let test_sticker_fields () =
  let sticker =
    json
      {|{"id":"s","name":"Sticker","pack_id":"p","user":{"id":"u","username":"a"}}|}
    |> Sticker.of_yojson |> ok "sticker fields"
  in
  check_string_opt "sticker pack_id" (Sticker.pack_id sticker) (Some "p");
  check_string "sticker user" (User.id (Option.get (Sticker.user sticker))) "u";
  let pack =
    json
      {|{"id":"pack","stickers":[{"id":"s","name":"Sticker"}],"name":"Pack","sku_id":"sku","cover_sticker_id":"cover","description":"desc","banner_asset_id":"banner"}|}
    |> Sticker_pack.of_yojson |> ok "sticker pack"
  in
  check_string "sticker pack id" (Sticker_pack.id pack) "pack";
  check_int "sticker pack stickers" (List.length (Sticker_pack.stickers pack)) 1;
  check_string "sticker pack name" (Sticker_pack.name pack) "Pack";
  check_string "sticker pack sku" (Sticker_pack.sku_id pack) "sku";
  check_string_opt "sticker pack cover"
    (Sticker_pack.cover_sticker_id pack)
    (Some "cover");
  check_string "sticker pack description" (Sticker_pack.description pack) "desc";
  check_string_opt "sticker pack banner"
    (Sticker_pack.banner_asset_id pack)
    (Some "banner")

let test_invite_fields () =
  let invite =
    json
      {|{"type":0,"code":"abc","uses":4,"max_uses":10,"max_age":3600,"temporary":true,"created_at":"2026-01-01T00:00:00+00:00"}|}
    |> Invite.of_yojson |> ok "invite fields"
  in
  check_int_opt "invite uses" (Invite.uses invite) (Some 4);
  check_int_opt "invite max_uses" (Invite.max_uses invite) (Some 10);
  check_int_opt "invite max_age" (Invite.max_age invite) (Some 3600);
  check_bool_opt "invite temporary" (Invite.temporary invite) (Some true);
  check_string_opt "invite created_at" (Invite.created_at invite)
    (Some "2026-01-01T00:00:00+00:00")

let test_user_fields () =
  let user =
    json
      {|{"id":"u","username":"a","system":true,"flags":5,"banner":"b","accent_color":16711680,"avatar_decoration":"hash","avatar_decoration_data":{"asset":"a","sku_id":"s"}}|}
    |> User.of_yojson |> ok "user fields"
  in
  check_bool "user system" (User.system user) true;
  check_int "user flags" (User.flags user) 5;
  check_string_opt "user banner" (User.banner user) (Some "b");
  check_int_opt "user accent_color" (User.accent_color user) (Some 16711680);
  check_string_opt "user avatar_decoration"
    (User.avatar_decoration user)
    (Some "hash");
  let decoration = Option.get (User.avatar_decoration_data user) in
  check_string "user avatar decoration asset"
    (User.Avatar_decoration_data.asset decoration)
    "a";
  check_string_opt "user avatar decoration sku"
    (User.Avatar_decoration_data.sku_id decoration)
    (Some "s");
  let data_only =
    json {|{"id":"u","username":"a","avatar_decoration_data":{"asset":"data"}}|}
    |> User.of_yojson |> ok "user data decoration"
  in
  check_string_opt "user data decoration fallback"
    (User.avatar_decoration data_only)
    (Some "data")

let test_message_fields () =
  let message =
    json
      {|{"id":"m","channel_id":"c","content":"x","author":{"id":"u","username":"a"},"system":true,"call":{"participants":[{"id":"u","username":"a"}],"ended_timestamp":"end"},"message_reference":{"message_id":"r","channel_id":"c","guild_id":"g","fail_if_not_exists":false,"type":0},"mentions":[{"id":"u","username":"a"}],"mention_roles":["r1"],"mention_channels":[{"id":"c2","guild_id":"g","type":0,"name":"general"}],"mention_everyone":true}|}
    |> Message.of_yojson |> ok "message fields"
  in
  check_bool "message system" (Message.system message) true;
  let call = Option.get (Message.call message) in
  check_int "message call participants"
    (List.length (Message.Call.participants call))
    1;
  check_string_opt "message call ended_timestamp"
    (Message.Call.ended_timestamp call)
    (Some "end");
  let reference = Option.get (Message.reference message) in
  check_string_opt "message reference id"
    (Message.Reference.message_id reference)
    (Some "r");
  check_string_opt "message reference channel"
    (Message.Reference.channel_id reference)
    (Some "c");
  check_string_opt "message reference guild"
    (Message.Reference.guild_id reference)
    (Some "g");
  check_bool "message reference fail_if_not_exists"
    (Message.Reference.fail_if_not_exists reference)
    false;
  let mentions = Message.mentions_data message in
  check_bool "message mentions everyone"
    (Message.Mentions.everyone mentions)
    true;
  check_bool "message mentions user"
    (Message.Mentions.user mentions "u" <> None)
    true;
  check_bool "message mentions role" (Message.Mentions.role mentions "r1") true;
  check_bool "message mentions channel"
    (Message.Mentions.channel mentions "c2" <> None)
    true

let test_directory_channel () =
  let channel =
    json {|{"id":"d","type":14,"guild_id":"g","name":"directory"}|}
    |> Channel.of_yojson |> ok "directory channel"
  in
  check_int "directory type" (Channel.type_ channel) 14;
  check_that
    (match channel with
    | Channel.Directory value -> value.Channel.common.Channel.id = "d"
    | _ -> false)

let test_voice_region () =
  let region =
    json
      {|{"id":"us","name":"US","optimal":true,"deprecated":false,"custom":true}|}
    |> Voice_region.of_yojson |> ok "voice region"
  in
  check_string "voice region id" (Voice_region.id region) "us";
  check_string "voice region name" (Voice_region.name region) "US";
  check_bool "voice region optimal" (Voice_region.optimal region) true;
  check_bool "voice region deprecated" (Voice_region.deprecated region) false;
  check_bool "voice region custom" (Voice_region.custom region) true

let test_activity_instance () =
  let instance =
    json
      {|{"application_id":"app","instance":true,"launch_id":"launch","location":{"id":"l","kind":"voice","channel_id":"c","guild_id":"g"}}|}
    |> Activity_instance.of_yojson |> ok "activity instance"
  in
  check_string "activity instance application"
    (Activity_instance.application_id instance)
    "app";
  check_bool "activity instance instance"
    (Activity_instance.instance instance)
    true;
  check_string_opt "activity instance launch_id"
    (Activity_instance.launch_id instance)
    (Some "launch");
  let location = Option.get (Activity_instance.location instance) in
  check_string "activity location id"
    (Activity_instance.Location.id location)
    "l";
  check_string "activity location kind"
    (Activity_instance.Location.kind location)
    "voice";
  check_string "activity location channel"
    (Activity_instance.Location.channel_id location)
    "c";
  check_string_opt "activity location guild"
    (Activity_instance.Location.guild_id location)
    (Some "g")

let test_oauth2_guild () =
  let guild =
    json
      {|{"id":"g","name":"Guild","icon":"i","banner":"b","owner":true,"permissions":"8","features":["COMMUNITY"],"approximate_member_count":10,"approximate_presence_count":2}|}
    |> Oauth2_guild.of_yojson |> ok "oauth2 guild"
  in
  check_string "oauth2 guild id" (Oauth2_guild.id guild) "g";
  check_bool "oauth2 guild owner" (Oauth2_guild.owner guild) true;
  check_bool "oauth2 guild permissions"
    (Permission.has (Oauth2_guild.permissions guild) Permission.administrator)
    true;
  check_list "oauth2 guild features"
    (Oauth2_guild.features guild)
    [ "COMMUNITY" ];
  check_int_opt "oauth2 guild members"
    (Oauth2_guild.approximate_member_count guild)
    (Some 10);
  check_int_opt "oauth2 guild presences"
    (Oauth2_guild.approximate_presence_count guild)
    (Some 2)

let test_interaction_callback () =
  let response =
    json
      {|{"interaction":{"id":"i","type":4,"response_message_id":"m","response_message_loading":true,"response_message_ephemeral":true},"resource":{"type":4,"data":{"message":{"id":"m","channel_id":"c","content":"x","author":{"id":"u","username":"a"}},"choices":[{"name":"one","value":"1"}]}}}|}
    |> Interaction.Callback_response.of_yojson |> ok "callback response"
  in
  let interaction = Interaction.Callback_response.interaction response in
  check_string "callback response interaction id"
    interaction.Interaction.Callback_response.id "i";
  check_int "callback response interaction type"
    interaction.Interaction.Callback_response.type_ 4;
  check_string_opt "callback response message id"
    interaction.Interaction.Callback_response.response_message_id (Some "m");
  check_bool "callback response loading"
    interaction.Interaction.Callback_response.response_message_loading true;
  check_bool "callback response ephemeral"
    interaction.Interaction.Callback_response.response_message_ephemeral true;
  let resource = Option.get (Interaction.Callback_response.resource response) in
  check_int "callback resource type"
    (Interaction.Callback_resource.type_ resource)
    4;
  check_string "callback resource message"
    (Message.id (Option.get (Interaction.Callback_resource.message resource)))
    "m";
  check_int "callback resource choices"
    (List.length (Interaction.Callback_resource.choices resource))
    1;
  let direct =
    json
      {|{"interaction":{"id":"i","type":4},"resource":{"type":4,"data":{"id":"m","channel_id":"c","content":"x","author":{"id":"u","username":"a"}}}}|}
    |> Interaction.Callback_response.of_yojson
    |> ok "callback response direct"
  in
  let resource = Option.get (Interaction.Callback_response.resource direct) in
  check_string "callback resource direct message"
    (Message.id (Option.get (Interaction.Callback_resource.message resource)))
    "m"

let test_poll_voter_structures () =
  let partial =
    json {|{"answer_id":1,"poll_media":{"text":"A"}}|}
    |> Poll.Answer.Partial.of_yojson |> ok "poll answer partial"
  in
  check_int_opt "poll answer partial id"
    (Poll.Answer.Partial.answer_id partial)
    (Some 1);
  check_string_opt "poll answer partial text"
    (Option.bind (Poll.Answer.Partial.media partial) Poll.Media.text)
    (Some "A");
  let answer =
    json {|{"answer_id":2,"poll_media":{"text":"B"}}|}
    |> Poll.Answer.of_yojson |> ok "poll answer"
  in
  check_int "poll answer id" (Poll.Answer.answer_id answer) 2;
  check_string_opt "poll answer text"
    (Poll.Media.text (Poll.Answer.media answer))
    (Some "B")

let test_components () =
  let text =
    json {|{"type":10,"id":1,"content":"hello"}|}
    |> Component.of_yojson |> ok "text display"
  in
  (match text with
  | Component.Text_display value ->
      check_int_opt "text display id" (Component.Text_display.id value) (Some 1);
      check_string "text display content"
        (Component.Text_display.content value)
        "hello"
  | _ -> check "text display variant" false);
  let thumbnail =
    json
      {|{"type":11,"id":2,"media":{"url":"https://i","proxy_url":"https://p","height":1,"width":2,"content_type":"image/png","attachment_id":"a"},"description":"d","spoiler":true}|}
    |> Component.of_yojson |> ok "thumbnail"
  in
  (match thumbnail with
  | Component.Thumbnail value ->
      check_int_opt "thumbnail id" (Component.Thumbnail.id value) (Some 2);
      check_string "thumbnail url"
        (Component.Unfurled_media_item.url (Component.Thumbnail.media value))
        "https://i";
      check_string_opt "thumbnail description"
        (Component.Thumbnail.description value)
        (Some "d");
      check_bool "thumbnail spoiler" (Component.Thumbnail.spoiler value) true
  | _ -> check "thumbnail variant" false);
  let gallery =
    json
      {|{"type":12,"id":3,"items":[{"media":{"url":"https://i"},"description":"d","spoiler":true}]}|}
    |> Component.of_yojson |> ok "media gallery"
  in
  (match gallery with
  | Component.Media_gallery value ->
      check_int "media gallery items"
        (List.length (Component.Media_gallery.items value))
        1;
      let item = List.hd (Component.Media_gallery.items value) in
      check_string "media gallery item url"
        (Component.Unfurled_media_item.url
           (Component.Media_gallery_item.media item))
        "https://i";
      check_bool "media gallery item spoiler"
        (Component.Media_gallery_item.spoiler item)
        true
  | _ -> check "media gallery variant" false);
  let file =
    json
      {|{"type":13,"id":4,"file":{"url":"https://f"},"spoiler":false,"name":"f"}|}
    |> Component.of_yojson |> ok "file component"
  in
  (match file with
  | Component.File value ->
      check_string "file component url"
        (Component.Unfurled_media_item.url (Component.File.file value))
        "https://f";
      check_string_opt "file component name"
        (Component.File.name value)
        (Some "f")
  | _ -> check "file variant" false);
  let separator =
    json {|{"type":14,"id":5,"divider":false,"spacing":2}|}
    |> Component.of_yojson |> ok "separator"
  in
  (match separator with
  | Component.Separator value ->
      check_bool "separator divider" (Component.Separator.divider value) false;
      check_int "separator spacing" (Component.Separator.spacing value) 2
  | _ -> check "separator variant" false);
  let section =
    json
      {|{"type":9,"id":6,"components":[{"type":10,"content":"text"}],"accessory":{"type":11,"media":{"url":"https://i"}}}|}
    |> Component.of_yojson |> ok "section"
  in
  (match section with
  | Component.Section value ->
      check_int "section components" (List.length value.Component.components) 1;
      check_that
        (match value.Component.accessory with
        | Some (Component.Thumbnail _) -> true
        | _ -> false)
  | _ -> check "section variant" false);
  let container =
    json
      {|{"type":17,"id":7,"accent_color":123,"spoiler":true,"components":[{"type":10,"content":"text"}]}|}
    |> Component.of_yojson |> ok "container"
  in
  (match container with
  | Component.Container value ->
      check_int "container components"
        (List.length value.Component.components)
        1;
      check_int_opt "container accent_color" value.Component.accent_color
        (Some 123);
      check_bool "container spoiler" value.Component.spoiler true
  | _ -> check "container variant" false);
  let label =
    json
      {|{"type":18,"id":8,"label":"Label","description":"desc","component":{"type":4,"custom_id":"c","style":1,"label":"Input"}}|}
    |> Component.of_yojson |> ok "label"
  in
  match label with
  | Component.Label value ->
      check_string "label text" value.Component.label "Label";
      check_string_opt "label description" value.Component.description
        (Some "desc");
      check_that
        (match value.Component.component with
        | Component.Text_input _ -> true
        | _ -> false)
  | _ -> check "label variant" false

let () =
  test_flags ();
  test_enums ();
  test_guild_fields ();
  test_member_flags ();
  test_role_tags ();
  test_sticker_fields ();
  test_invite_fields ();
  test_user_fields ();
  test_message_fields ();
  test_directory_channel ();
  test_voice_region ();
  test_activity_instance ();
  test_oauth2_guild ();
  test_interaction_callback ();
  test_poll_voter_structures ();
  test_components ();
  finish ()
