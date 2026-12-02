let has_any (t : int) (flags : int) : bool = t land flags <> 0
let has_all (t : int) (flags : int) : bool = t land flags = flags
let has = has_any
let pp (fmt : Format.formatter) (t : int) : unit = Format.fprintf fmt "%d" t
let equal = Int.equal
let show = string_of_int

module User = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let staff = 1 lsl 0
  let partner = 1 lsl 1
  let hypesquad = 1 lsl 2
  let bug_hunter_level_1 = 1 lsl 3
  let hypesquad_online_house_1 = 1 lsl 6
  let hypesquad_online_house_2 = 1 lsl 7
  let hypesquad_online_house_3 = 1 lsl 8
  let premium_early_supporter = 1 lsl 9
  let team_pseudo_user = 1 lsl 10
  let bug_hunter_level_2 = 1 lsl 14
  let verified_bot = 1 lsl 16
  let verified_developer = 1 lsl 17
  let certified_moderator = 1 lsl 18
  let bot_http_interactions = 1 lsl 19
  let active_developer = 1 lsl 22
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Guild_member = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let did_rejoin = 1 lsl 0
  let completed_onboarding = 1 lsl 1
  let bypasses_verification = 1 lsl 2
  let started_onboarding = 1 lsl 3
  let is_guest = 1 lsl 4
  let started_home_actions = 1 lsl 5
  let completed_home_actions = 1 lsl 6
  let automod_quarantined_username = 1 lsl 7
  let dm_settings_upsell_acknowledged = 1 lsl 9
  let automod_quarantined_guild_tag = 1 lsl 10
  let role_subscription_sanctioned = 1 lsl 11
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Role = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let in_prompt = 1 lsl 0
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Message = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let crossposted = 1 lsl 0
  let is_crosspost = 1 lsl 1
  let suppress_embeds = 1 lsl 2
  let source_message_deleted = 1 lsl 3
  let urgent = 1 lsl 4
  let has_thread = 1 lsl 5
  let ephemeral = 1 lsl 6
  let loading = 1 lsl 7
  let failed_to_mention_roles_in_thread = 1 lsl 8
  let suppress_notifications = 1 lsl 12
  let is_voice_message = 1 lsl 13
  let has_snapshot = 1 lsl 14
  let is_components_v2 = 1 lsl 15
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Channel = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let pinned = 1 lsl 1
  let require_tag = 1 lsl 4
  let hide_media_download_options = 1 lsl 15
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Attachment = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let is_clip = 1 lsl 0
  let is_thumbnail = 1 lsl 1
  let is_remix = 1 lsl 2
  let is_spoiler = 1 lsl 3
  let is_animated = 1 lsl 4
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Application = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let gateway_presence = 1 lsl 12
  let gateway_presence_limited = 1 lsl 13
  let gateway_guild_members = 1 lsl 14
  let gateway_guild_members_limited = 1 lsl 15
  let verification_pending_guild_limit = 1 lsl 16
  let embedded = 1 lsl 17
  let gateway_message_content = 1 lsl 18
  let gateway_message_content_limited = 1 lsl 19
  let application_command_badge = 1 lsl 23
  let active = 1 lsl 24
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Sku = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let available = 1 lsl 0
  let guild_subscription = 1 lsl 1
  let user_subscription = 1 lsl 2
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module System_channel = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let suppress_join_notifications = 1 lsl 0
  let suppress_premium_subscriptions = 1 lsl 1
  let suppress_guild_reminder_notifications = 1 lsl 2
  let suppress_join_notification_replies = 1 lsl 3
  let suppress_role_subscription_purchase_notifications = 1 lsl 4
  let suppress_role_subscription_purchase_notification_replies = 1 lsl 5
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Thread_member = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let has_interacted = 1 lsl 0
  let all_messages = 1 lsl 1
  let only_mentions = 1 lsl 2
  let no_messages = 1 lsl 3
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Invite = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let guest = 1 lsl 0
  let application_bypasses_guild_check = 1 lsl 1
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end

module Activity = struct
  type t = int

  let of_int (value : int) : t = value
  let to_int (value : t) : int = value
  let instance = 1 lsl 0
  let join = 1 lsl 1
  let spectate = 1 lsl 2
  let join_request = 1 lsl 3
  let sync = 1 lsl 4
  let play = 1 lsl 5
  let party_privacy_friends = 1 lsl 6
  let party_privacy_voice_channel = 1 lsl 7
  let embedded = 1 lsl 8
  let has = has
  let has_any = has_any
  let has_all = has_all
  let pp = pp
  let equal = equal
  let show = show
end
