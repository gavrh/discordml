module type Client = sig
  type t

  type shard_status =
    | Shard_disconnected
    | Shard_connecting
    | Shard_identifying
    | Shard_resuming
    | Shard_ready
    | Shard_reconnecting

  type shard_info
  type status = Presence.status = Online | Idle | Dnd | Invisible
  type activity = Presence.activity

  type cache_options = {
    message_limit : int;
    member_limit : int option;
    presence_limit : int option;
    reaction_limit : int option;
    thread_member_limit : int option;
    voice_state_limit : int option;
  }

  val default_cache_options : cache_options
  val cache_options : t -> cache_options
  val set_cache_options : t -> cache_options -> unit
  val update_cache_options : t -> (cache_options -> cache_options) -> unit
  val sweep : t -> int
  val shard_id : shard_info -> int
  val shard_status : shard_info -> shard_status
  val shard_ping : shard_info -> float option
  val shard_session_id : shard_info -> string option
  val token : t -> string option
  val create : int -> t
  val start : env:Eio_unix.Stdenv.base -> t -> string -> unit

  val start_shard :
    env:Eio_unix.Stdenv.base ->
    t ->
    string ->
    shard_id:int ->
    shard_count:int ->
    unit

  val destroy : t -> unit
  val is_ready : t -> bool
  val ready_at : t -> float option
  val ready_timestamp : t -> float option
  val uptime : t -> float option
  val ping : t -> float option
  val shard_count : t -> int
  val shards : t -> shard_info list
  val guild : t -> string -> Guild.t option
  val channel : t -> string -> Channel.t option
  val member : t -> guild_id:string -> user_id:string -> Member.t option
  val presence : t -> guild_id:string -> user_id:string -> Presence.t option
  val message : t -> channel_id:string -> message_id:string -> Message.t option
  val user_by_id : t -> string -> User.t option
  val role : t -> guild_id:string -> role_id:string -> Role.t option
  val reaction : t -> message_id:string -> emoji:string -> Reaction.t option

  val thread_member :
    t -> thread_id:string -> user_id:string -> Thread_member.t option

  val scheduled_event :
    t -> guild_id:string -> event_id:string -> Guild_scheduled_event.t option

  val stage_instance :
    t -> guild_id:string -> channel_id:string -> Stage_instance.t option

  val auto_moderation_rule :
    t -> guild_id:string -> rule_id:string -> Auto_moderation.t option

  val integration :
    t -> guild_id:string -> integration_id:string -> Integration.t option

  val voice_state :
    t -> guild_id:string -> user_id:string -> Voice_state.t option

  val join_voice :
    ?self_mute:bool ->
    ?self_deaf:bool ->
    t ->
    guild_id:string ->
    channel_id:string ->
    Voice.t

  val leave_voice : t -> Voice.t -> unit
  val voice_connection : t -> guild_id:string -> Voice.t option
  val entitlement : t -> string -> Entitlement.t option
  val subscription : t -> string -> Subscription.t option

  val soundboard_sound :
    t -> guild_id:string -> sound_id:string -> Soundboard_sound.t option

  val user : t -> User.t option
  val application : t -> Application.t option
  val fetch_application : t -> Application.t

  val edit_self :
    t ->
    ?username:string ->
    ?avatar:string option ->
    ?banner:string option ->
    unit ->
    User.t

  val set_presence :
    t -> status:status -> ?activity:activity -> ?afk:bool -> unit -> unit

  val clear_presence : t -> unit
  val rest : t -> Rest.t
  val guilds : t -> Guild.t list
  val channels : t -> guild_id:string -> Channel.t list
  val members : t -> guild_id:string -> Member.t list
  val messages : t -> channel_id:string -> Message.t list
  val cache_message : t -> Message.t -> unit
  val fetch_channel : t -> string -> Channel.t
  val fetch_guild : t -> string -> Guild.t
  val fetch_member : t -> guild_id:string -> user_id:string -> Member.t
  val on_ready : t -> (t -> unit) -> unit
  val on_resumed : t -> (t -> unit) -> unit
  val on_invalidated : t -> (t -> Event_payload.Invalidated.t -> unit) -> unit
  val on_debug : t -> (t -> Event_payload.Log.t -> unit) -> unit
  val on_warn : t -> (t -> Event_payload.Log.t -> unit) -> unit
  val on_error : t -> (t -> Event_payload.Log.t -> unit) -> unit
  val on_shard_ready : t -> (t -> Event_payload.Shard_ready.t -> unit) -> unit
  val on_shard_resume : t -> (t -> Event_payload.Shard_resume.t -> unit) -> unit

  val on_shard_disconnect :
    t -> (t -> Event_payload.Shard_disconnect.t -> unit) -> unit

  val on_shard_error : t -> (t -> Event_payload.Shard_error.t -> unit) -> unit

  val on_shard_reconnecting :
    t -> (t -> Event_payload.Shard_reconnecting.t -> unit) -> unit

  val on_application_command_permissions_update :
    t ->
    (t -> Event_payload.Application_command_permissions_update.t -> unit) ->
    unit

  val on_auto_moderation_rule_create :
    t -> (t -> Auto_moderation.t -> unit) -> unit

  val on_auto_moderation_rule_update :
    t -> (t -> Auto_moderation.t option -> Auto_moderation.t -> unit) -> unit

  val on_auto_moderation_rule_delete :
    t -> (t -> Event_payload.Auto_moderation_rule_delete.t -> unit) -> unit

  val on_auto_moderation_action_execution :
    t -> (t -> Event_payload.Auto_moderation_action_execution.t -> unit) -> unit

  val on_channel_create : t -> (t -> Channel.t -> unit) -> unit

  val on_channel_update :
    t -> (t -> Channel.t option -> Channel.t -> unit) -> unit

  val on_channel_delete :
    t -> (t -> Event_payload.Channel_delete.t -> unit) -> unit

  val on_channel_pins_update :
    t -> (t -> Event_payload.Channel_pins_update.t -> unit) -> unit

  val on_thread_create : t -> (t -> Channel.t -> bool -> unit) -> unit

  val on_thread_update :
    t -> (t -> Channel.t option -> Channel.t -> unit) -> unit

  val on_thread_delete :
    t -> (t -> Event_payload.Channel_delete.t -> unit) -> unit

  val on_thread_list_sync :
    t -> (t -> Event_payload.Thread_list_sync.t -> unit) -> unit

  val on_thread_member_update :
    t -> (t -> Thread_member.t option -> Thread_member.t -> unit) -> unit

  val on_thread_members_update :
    t -> (t -> Event_payload.Thread_members_update.t -> unit) -> unit

  val on_voice_channel_status_update :
    t -> (t -> Event_payload.Voice_channel_status_update.t -> unit) -> unit

  val on_voice_channel_start_time_update :
    t -> (t -> Event_payload.Voice_channel_start_time_update.t -> unit) -> unit

  val on_entitlement_create : t -> (t -> Entitlement.t -> unit) -> unit

  val on_entitlement_update :
    t -> (t -> Entitlement.t option -> Entitlement.t -> unit) -> unit

  val on_entitlement_delete : t -> (t -> Entitlement.t -> unit) -> unit
  val on_subscription_create : t -> (t -> Subscription.t -> unit) -> unit

  val on_subscription_update :
    t -> (t -> Subscription.t option -> Subscription.t -> unit) -> unit

  val on_subscription_delete : t -> (t -> Subscription.t -> unit) -> unit
  val on_guild_create : t -> (t -> Guild.t -> unit) -> unit
  val on_guild_update : t -> (t -> Guild.t option -> Guild.t -> unit) -> unit
  val on_guild_delete : t -> (t -> Event_payload.Guild_delete.t -> unit) -> unit

  val on_guild_audit_log_entry_create :
    t -> (t -> Event_payload.Guild_audit_log_entry.t -> unit) -> unit

  val on_guild_available : t -> (t -> Guild.t -> unit) -> unit

  val on_guild_unavailable :
    t -> (t -> Event_payload.Guild_unavailable.t -> unit) -> unit

  val on_guild_ban_add : t -> (t -> string -> Guild_ban.t -> unit) -> unit
  val on_guild_ban_remove : t -> (t -> string -> Guild_ban.t -> unit) -> unit

  val on_guild_emojis_update :
    t -> (t -> string -> Emoji.t list -> Emoji.t list -> unit) -> unit

  val on_guild_stickers_update :
    t -> (t -> string -> Sticker.t list -> Sticker.t list -> unit) -> unit

  val on_emoji_create : t -> (t -> Emoji.t -> unit) -> unit
  val on_emoji_update : t -> (t -> Emoji.t -> Emoji.t -> unit) -> unit
  val on_emoji_delete : t -> (t -> Emoji.t -> unit) -> unit
  val on_sticker_create : t -> (t -> Sticker.t -> unit) -> unit
  val on_sticker_update : t -> (t -> Sticker.t -> Sticker.t -> unit) -> unit
  val on_sticker_delete : t -> (t -> Sticker.t -> unit) -> unit

  val on_guild_integrations_update :
    t -> (t -> string -> Guild.t option -> unit) -> unit

  val on_guild_member_add : t -> (t -> string -> Member.t -> unit) -> unit

  val on_guild_member_available :
    t -> (t -> Event_payload.Guild_member_available.t -> unit) -> unit

  val on_guild_member_remove :
    t -> (t -> Event_payload.Member_remove.t -> unit) -> unit

  val on_guild_member_update :
    t -> (t -> string -> Member.t option -> Member.t -> unit) -> unit

  val on_guild_members_chunk :
    t -> (t -> Event_payload.Guild_members_chunk.t -> unit) -> unit

  val on_guild_role_create : t -> (t -> string -> Role.t -> unit) -> unit

  val on_guild_role_update :
    t -> (t -> string -> Role.t option -> Role.t -> unit) -> unit

  val on_guild_role_delete :
    t -> (t -> Event_payload.Role_delete.t -> unit) -> unit

  val on_guild_scheduled_event_create :
    t -> (t -> Guild_scheduled_event.t -> unit) -> unit

  val on_guild_scheduled_event_update :
    t ->
    (t -> Guild_scheduled_event.t option -> Guild_scheduled_event.t -> unit) ->
    unit

  val on_guild_scheduled_event_delete :
    t -> (t -> Guild_scheduled_event.t -> unit) -> unit

  val on_guild_scheduled_event_user_add :
    t -> (t -> Event_payload.Guild_scheduled_event_user.t -> unit) -> unit

  val on_guild_scheduled_event_user_remove :
    t -> (t -> Event_payload.Guild_scheduled_event_user.t -> unit) -> unit

  val on_guild_soundboard_sound_create :
    t -> (t -> Soundboard_sound.t -> unit) -> unit

  val on_guild_soundboard_sound_update :
    t -> (t -> Soundboard_sound.t option -> Soundboard_sound.t -> unit) -> unit

  val on_guild_soundboard_sound_delete :
    t -> (t -> Soundboard_sound.t -> unit) -> unit

  val on_guild_soundboard_sound_delete_partial :
    t -> (t -> Event_payload.Guild_soundboard_sound_delete.t -> unit) -> unit

  val on_guild_soundboard_sounds_update :
    t -> (t -> Event_payload.Guild_soundboard_sounds_update.t -> unit) -> unit

  val on_integration_create : t -> (t -> Integration.t -> unit) -> unit

  val on_integration_update :
    t -> (t -> Integration.t option -> Integration.t -> unit) -> unit

  val on_integration_delete :
    t -> (t -> Event_payload.Integration_delete.t -> unit) -> unit

  val on_interaction_create : t -> (t -> Interaction.t -> unit) -> unit

  val on_command :
    t ->
    string ->
    (t -> Interaction.t -> Interaction.Command_data.t -> unit) ->
    unit

  val on_autocomplete :
    t ->
    string ->
    (t -> Interaction.t -> Interaction.Autocomplete_data.t -> unit) ->
    unit

  val on_component :
    t ->
    string ->
    (t -> Interaction.t -> Interaction.Component_data.t -> unit) ->
    unit

  val on_modal :
    t ->
    string ->
    (t -> Interaction.t -> Interaction.Modal_data.t -> unit) ->
    unit

  val collect_component :
    t ->
    clock:'a Eio.Time.clock ->
    ?timeout:float ->
    (Interaction.t -> Interaction.Component_data.t -> bool) ->
    Interaction.t option

  val collect_modal :
    t ->
    clock:'a Eio.Time.clock ->
    ?timeout:float ->
    (Interaction.t -> Interaction.Modal_data.t -> bool) ->
    Interaction.t option

  val on_invite_create :
    t -> (t -> Event_payload.Invite_create.t -> unit) -> unit

  val on_invite_delete :
    t -> (t -> Event_payload.Invite_delete.t -> unit) -> unit

  val on_message : t -> (t -> Message.t -> unit) -> unit

  val on_message_update :
    t -> (t -> Message.t option -> Message_update.t -> unit) -> unit

  val on_message_delete :
    t -> (t -> Event_payload.Message_delete.t -> unit) -> unit

  val on_message_delete_bulk :
    t -> (t -> Event_payload.Message_delete_bulk.t -> unit) -> unit

  val on_message_reaction_add :
    t -> (t -> Event_payload.Message_reaction.t -> unit) -> unit

  val on_message_reaction_remove :
    t -> (t -> Event_payload.Message_reaction.t -> unit) -> unit

  val on_message_reaction_remove_all :
    t -> (t -> Event_payload.Message_reaction_remove_all.t -> unit) -> unit

  val on_message_reaction_remove_emoji :
    t -> (t -> Event_payload.Message_reaction_remove_emoji.t -> unit) -> unit

  val on_message_poll_vote_add :
    t -> (t -> Event_payload.Message_poll_vote.t -> unit) -> unit

  val on_message_poll_vote_remove :
    t -> (t -> Event_payload.Message_poll_vote.t -> unit) -> unit

  val on_presence_update :
    t -> (t -> Presence.t option -> Presence.t -> unit) -> unit

  val on_stage_instance_create : t -> (t -> Stage_instance.t -> unit) -> unit

  val on_stage_instance_update :
    t -> (t -> Stage_instance.t option -> Stage_instance.t -> unit) -> unit

  val on_stage_instance_delete :
    t -> (t -> Event_payload.Stage_instance_delete.t -> unit) -> unit

  val on_typing_start : t -> (t -> Typing.t -> unit) -> unit
  val on_user_update : t -> (t -> User.t option -> User.t -> unit) -> unit

  val on_voice_channel_effect_send :
    t -> (t -> Event_payload.Voice_channel_effect.t -> unit) -> unit

  val on_voice_state_update :
    t -> (t -> Voice_state.t option -> Voice_state.t -> unit) -> unit

  val on_voice_server_update :
    t -> (t -> Event_payload.Voice_server_update.t -> unit) -> unit

  val on_webhooks_update :
    t -> (t -> Event_payload.Webhooks_update.t -> unit) -> unit

  val show : t -> string
end

include (
  struct
    module String_set = Set.Make (String)

    exception Destroyed

    type shard_status =
      | Shard_disconnected
      | Shard_connecting
      | Shard_identifying
      | Shard_resuming
      | Shard_ready
      | Shard_reconnecting

    type shard_info = {
      id : int;
      status : shard_status;
      ping : float option;
      session_id : string option;
    }

    type status = Presence.status = Online | Idle | Dnd | Invisible
    type activity = Presence.activity

    let shard_id (info : shard_info) : int = info.id
    let shard_status (info : shard_info) : shard_status = info.status
    let shard_ping (info : shard_info) : float option = info.ping
    let shard_session_id (info : shard_info) : string option = info.session_id

    type snapshot = {
      guild : Guild.t option;
      channel : Channel.t option;
      member : Member.t option;
      presence : Presence.t option;
      role : Role.t option;
      user : User.t option;
      thread_member : Thread_member.t option;
      thread_members : Thread_member.t list;
      emojis : Emoji.t list;
      stickers : Sticker.t list;
      scheduled_event : Guild_scheduled_event.t option;
      auto_moderation_rule : Auto_moderation.t option;
      integration : Integration.t option;
      voice_state : Voice_state.t option;
      entitlement : Entitlement.t option;
      subscription : Subscription.t option;
      soundboard_sound : Soundboard_sound.t option;
      stage_instance : Stage_instance.t option;
    }

    type cache_options = {
      message_limit : int;
      member_limit : int option;
      presence_limit : int option;
      reaction_limit : int option;
      thread_member_limit : int option;
      voice_state_limit : int option;
    }
    [@@deriving show, eq]

    let default_cache_options : cache_options =
      {
        message_limit = 200;
        member_limit = None;
        presence_limit = None;
        reaction_limit = None;
        thread_member_limit = None;
        voice_state_limit = None;
      }

    type key_order = (string * string) Queue.t

    type collector = {
      matches : Interaction.t -> bool;
      promise : Interaction.t option Eio.Promise.t;
      resolver : Interaction.t option Eio.Promise.u;
    }

    type t = {
      mutable token : string option;
          [@printer fun fmt _ -> Format.pp_print_string fmt "<redacted>"]
      intents : int;
      mutable cache_options : cache_options; [@opaque]
      guilds : (string, Guild.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      guilds_mutex : Eio.Mutex.t; [@opaque]
      channels : (string, Channel.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      channels_mutex : Eio.Mutex.t; [@opaque]
      members : (string * string, Member.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      members_mutex : Eio.Mutex.t; [@opaque]
      member_order : key_order; [@opaque]
      presences : (string * string, Presence.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      presences_mutex : Eio.Mutex.t; [@opaque]
      presence_order : key_order; [@opaque]
      messages : (string * string, Message.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      messages_mutex : Eio.Mutex.t; [@opaque]
      message_order : (string, string Queue.t) Hashtbl.t; [@opaque]
      users : (string, User.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      users_mutex : Eio.Mutex.t; [@opaque]
      roles : (string * string, Role.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      roles_mutex : Eio.Mutex.t; [@opaque]
      reactions : (string * string, Reaction.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      reactions_mutex : Eio.Mutex.t; [@opaque]
      reaction_order : key_order; [@opaque]
      thread_members : (string * string, Thread_member.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      thread_members_mutex : Eio.Mutex.t; [@opaque]
      thread_member_order : key_order; [@opaque]
      scheduled_events : (string * string, Guild_scheduled_event.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      scheduled_events_mutex : Eio.Mutex.t; [@opaque]
      stage_instances : (string * string, Stage_instance.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      stage_instances_mutex : Eio.Mutex.t; [@opaque]
      auto_moderation_rules : (string * string, Auto_moderation.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      auto_moderation_rules_mutex : Eio.Mutex.t; [@opaque]
      integrations : (string * string, Integration.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      integrations_mutex : Eio.Mutex.t; [@opaque]
      unavailable_guilds : (string, unit) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      unavailable_guilds_mutex : Eio.Mutex.t; [@opaque]
      voice_states : (string * string, Voice_state.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      voice_states_mutex : Eio.Mutex.t; [@opaque]
      voice_state_order : key_order; [@opaque]
      voice_connections : (string, Voice.t) Hashtbl.t; [@opaque]
      voice_connections_mutex : Eio.Mutex.t; [@opaque]
      entitlements : (string, Entitlement.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      entitlements_mutex : Eio.Mutex.t; [@opaque]
      subscriptions : (string, Subscription.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      subscriptions_mutex : Eio.Mutex.t; [@opaque]
      soundboard_sounds : (string * string, Soundboard_sound.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      soundboard_sounds_mutex : Eio.Mutex.t; [@opaque]
      decode_errors : (string * string) list Atomic.t; [@opaque]
      shards : (int, Discord_private.P_shard.t) Hashtbl.t;
          [@printer
            fun fmt tbl -> Format.fprintf fmt "[ ...%d ]" (Hashtbl.length tbl)]
      shards_mutex : Eio.Mutex.t; [@opaque]
      mutable sw : Eio.Switch.t option; [@opaque]
      mutable env : Eio_unix.Stdenv.base option; [@opaque]
      mutable num_shards : int;
      mutable ready_at : float option;
      mutable stopping : bool;
      handlers :
        ( Discord_private.P_event.t,
          (t -> snapshot -> Yojson.Safe.t -> unit) list )
        Hashtbl.t
        Atomic.t;
          [@opaque]
      message_handlers : (t -> Message.t -> unit) list Atomic.t; [@opaque]
      message_update_handlers :
        (t -> Message.t option -> Message_update.t -> unit) list Atomic.t;
          [@opaque]
      message_delete_handlers :
        (t -> Event_payload.Message_delete.t -> unit) list Atomic.t;
          [@opaque]
      message_delete_bulk_handlers :
        (t -> Event_payload.Message_delete_bulk.t -> unit) list Atomic.t;
          [@opaque]
      message_reaction_add_handlers :
        (t -> Event_payload.Message_reaction.t -> unit) list Atomic.t;
          [@opaque]
      message_reaction_remove_handlers :
        (t -> Event_payload.Message_reaction.t -> unit) list Atomic.t;
          [@opaque]
      message_reaction_remove_all_handlers :
        (t -> Event_payload.Message_reaction_remove_all.t -> unit) list Atomic.t;
          [@opaque]
      message_reaction_remove_emoji_handlers :
        (t -> Event_payload.Message_reaction_remove_emoji.t -> unit) list
        Atomic.t;
          [@opaque]
      emoji_create_handlers : (t -> Emoji.t -> unit) list Atomic.t; [@opaque]
      emoji_update_handlers : (t -> Emoji.t -> Emoji.t -> unit) list Atomic.t;
          [@opaque]
      emoji_delete_handlers : (t -> Emoji.t -> unit) list Atomic.t; [@opaque]
      sticker_create_handlers : (t -> Sticker.t -> unit) list Atomic.t;
          [@opaque]
      sticker_update_handlers :
        (t -> Sticker.t -> Sticker.t -> unit) list Atomic.t;
          [@opaque]
      sticker_delete_handlers : (t -> Sticker.t -> unit) list Atomic.t;
          [@opaque]
      guild_available_handlers : (t -> Guild.t -> unit) list Atomic.t; [@opaque]
      guild_unavailable_handlers :
        (t -> Event_payload.Guild_unavailable.t -> unit) list Atomic.t;
          [@opaque]
      guild_member_available_handlers :
        (t -> Event_payload.Guild_member_available.t -> unit) list Atomic.t;
          [@opaque]
      invalidated_handlers :
        (t -> Event_payload.Invalidated.t -> unit) list Atomic.t;
          [@opaque]
      debug_handlers : (t -> Event_payload.Log.t -> unit) list Atomic.t;
          [@opaque]
      warn_handlers : (t -> Event_payload.Log.t -> unit) list Atomic.t;
          [@opaque]
      error_handlers : (t -> Event_payload.Log.t -> unit) list Atomic.t;
          [@opaque]
      shard_ready_handlers :
        (t -> Event_payload.Shard_ready.t -> unit) list Atomic.t;
          [@opaque]
      shard_resume_handlers :
        (t -> Event_payload.Shard_resume.t -> unit) list Atomic.t;
          [@opaque]
      shard_disconnect_handlers :
        (t -> Event_payload.Shard_disconnect.t -> unit) list Atomic.t;
          [@opaque]
      shard_error_handlers :
        (t -> Event_payload.Shard_error.t -> unit) list Atomic.t;
          [@opaque]
      shard_reconnecting_handlers :
        (t -> Event_payload.Shard_reconnecting.t -> unit) list Atomic.t;
          [@opaque]
      collectors : collector list Atomic.t; [@opaque]
      interaction_handlers : (t -> Interaction.t -> unit) list Atomic.t;
          [@opaque]
      command_handlers :
        ( string,
          (t -> Interaction.t -> Interaction.Command_data.t -> unit) list )
        Hashtbl.t
        Atomic.t;
          [@opaque]
      autocomplete_handlers :
        ( string,
          (t -> Interaction.t -> Interaction.Autocomplete_data.t -> unit) list
        )
        Hashtbl.t
        Atomic.t;
          [@opaque]
      component_handlers :
        ( string,
          (t -> Interaction.t -> Interaction.Component_data.t -> unit) list )
        Hashtbl.t
        Atomic.t;
          [@opaque]
      modal_handlers :
        ( string,
          (t -> Interaction.t -> Interaction.Modal_data.t -> unit) list )
        Hashtbl.t
        Atomic.t;
          [@opaque]
      interaction_dispatch_installed : bool Atomic.t; [@opaque]
      mutable user : User.t option;
          [@printer
            fun fmt u ->
              match u with
              | Some u -> Format.pp_print_string fmt (User.show u)
              | None -> Format.pp_print_string fmt "None"]
      mutable application : Application.t option;
          [@printer
            fun fmt a ->
              match a with
              | Some a -> Application.pp fmt a
              | None -> Format.pp_print_string fmt "None"]
      application_fetch_started : bool Atomic.t; [@opaque]
      mutable rest : Rest.t option; [@opaque]
    }
    [@@deriving show]

    let token (c : t) : string option = c.token
    let cache_options (c : t) : cache_options = c.cache_options
    let is_ready (c : t) : bool = c.ready_at <> None
    let ready_at (c : t) : float option = c.ready_at
    let ready_timestamp (c : t) : float option = c.ready_at

    let uptime (c : t) : float option =
      match c.ready_at with
      | Some ready -> Some (Unix.gettimeofday () -. ready)
      | None -> None

    let shard_status_of_private (status : Discord_private.P_shard.status) :
        shard_status =
      match status with
      | Discord_private.P_shard.Disconnected -> Shard_disconnected
      | Discord_private.P_shard.Connecting -> Shard_connecting
      | Discord_private.P_shard.Identifying -> Shard_identifying
      | Discord_private.P_shard.Resuming -> Shard_resuming
      | Discord_private.P_shard.Ready -> Shard_ready
      | Discord_private.P_shard.Reconnecting -> Shard_reconnecting

    let shard_info (shard : Discord_private.P_shard.t) : shard_info =
      {
        id = Discord_private.P_shard.id shard;
        status = shard_status_of_private (Discord_private.P_shard.status shard);
        ping = Discord_private.P_shard.ping shard;
        session_id = Discord_private.P_shard.session_id shard;
      }

    let shards (c : t) : shard_info list =
      Eio.Mutex.use_ro c.shards_mutex (fun () ->
          Hashtbl.fold (fun _ shard acc -> shard_info shard :: acc) c.shards [])
      |> List.sort (fun a b -> compare a.id b.id)

    let shard_count (c : t) : int = c.num_shards

    let ping (c : t) : float option =
      let pings = List.filter_map shard_ping (shards c) in
      match pings with
      | [] -> None
      | _ ->
          Some
            (List.fold_left ( +. ) 0. pings /. float_of_int (List.length pings))

    let destroy (c : t) : unit =
      if not c.stopping then begin
        c.stopping <- true;
        c.ready_at <- None;
        match c.sw with Some sw -> Eio.Switch.fail sw Destroyed | None -> ()
      end

    let guild (c : t) (gid : string) : Guild.t option =
      Eio.Mutex.use_ro c.guilds_mutex (fun () -> Hashtbl.find_opt c.guilds gid)

    let channel (c : t) (cid : string) : Channel.t option =
      Eio.Mutex.use_ro c.channels_mutex (fun () ->
          Hashtbl.find_opt c.channels cid)

    let member (c : t) ~(guild_id : string) ~(user_id : string) :
        Member.t option =
      Eio.Mutex.use_ro c.members_mutex (fun () ->
          Hashtbl.find_opt c.members (guild_id, user_id))

    let presence (c : t) ~(guild_id : string) ~(user_id : string) :
        Presence.t option =
      Eio.Mutex.use_ro c.presences_mutex (fun () ->
          Hashtbl.find_opt c.presences (guild_id, user_id))

    let message (c : t) ~(channel_id : string) ~(message_id : string) :
        Message.t option =
      Eio.Mutex.use_ro c.messages_mutex (fun () ->
          Hashtbl.find_opt c.messages (channel_id, message_id))

    let user_by_id (c : t) (id : string) : User.t option =
      Eio.Mutex.use_ro c.users_mutex (fun () -> Hashtbl.find_opt c.users id)

    let role (c : t) ~(guild_id : string) ~(role_id : string) : Role.t option =
      Eio.Mutex.use_ro c.roles_mutex (fun () ->
          Hashtbl.find_opt c.roles (guild_id, role_id))

    let reaction (c : t) ~(message_id : string) ~(emoji : string) :
        Reaction.t option =
      Eio.Mutex.use_ro c.reactions_mutex (fun () ->
          Hashtbl.find_opt c.reactions (message_id, emoji))

    let thread_member (c : t) ~(thread_id : string) ~(user_id : string) :
        Thread_member.t option =
      Eio.Mutex.use_ro c.thread_members_mutex (fun () ->
          Hashtbl.find_opt c.thread_members (thread_id, user_id))

    let scheduled_event (c : t) ~(guild_id : string) ~(event_id : string) :
        Guild_scheduled_event.t option =
      Eio.Mutex.use_ro c.scheduled_events_mutex (fun () ->
          Hashtbl.find_opt c.scheduled_events (guild_id, event_id))

    let stage_instance (c : t) ~(guild_id : string) ~(channel_id : string) :
        Stage_instance.t option =
      Eio.Mutex.use_ro c.stage_instances_mutex (fun () ->
          Hashtbl.find_opt c.stage_instances (guild_id, channel_id))

    let auto_moderation_rule (c : t) ~(guild_id : string) ~(rule_id : string) :
        Auto_moderation.t option =
      Eio.Mutex.use_ro c.auto_moderation_rules_mutex (fun () ->
          Hashtbl.find_opt c.auto_moderation_rules (guild_id, rule_id))

    let integration (c : t) ~(guild_id : string) ~(integration_id : string) :
        Integration.t option =
      Eio.Mutex.use_ro c.integrations_mutex (fun () ->
          Hashtbl.find_opt c.integrations (guild_id, integration_id))

    let voice_state (c : t) ~(guild_id : string) ~(user_id : string) :
        Voice_state.t option =
      Eio.Mutex.use_ro c.voice_states_mutex (fun () ->
          Hashtbl.find_opt c.voice_states (guild_id, user_id))

    let voice_connection (c : t) ~(guild_id : string) : Voice.t option =
      Eio.Mutex.use_ro c.voice_connections_mutex (fun () ->
          Hashtbl.find_opt c.voice_connections guild_id)

    let shard_for_guild (c : t) (guild_id : string) :
        Discord_private.P_shard.t option =
      if c.num_shards <= 0 then None
      else
        let shard_id =
          Discord_private.P_shard.shard_id ~guild_id ~num_shards:c.num_shards
        in
        Eio.Mutex.use_ro c.shards_mutex (fun () ->
            Hashtbl.find_opt c.shards shard_id)

    let join_voice ?(self_mute = false) ?(self_deaf = false) (c : t)
        ~(guild_id : string) ~(channel_id : string) : Voice.t =
      let sw =
        match c.sw with Some sw -> sw | None -> failwith "client: not started"
      in
      let env =
        match c.env with
        | Some env -> env
        | None -> failwith "client: not started"
      in
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      let user_id =
        match c.user with
        | Some user -> User.id user
        | None -> failwith "client: not ready"
      in
      let shard =
        match shard_for_guild c guild_id with
        | Some shard -> shard
        | None -> failwith "client: shard not connected"
      in
      let send_gateway (payload : Yojson.Safe.t) : unit =
        match shard_for_guild c guild_id with
        | Some shard -> Discord_private.P_shard.send shard payload
        | None -> ()
      in
      (match voice_connection c ~guild_id with
      | Some old_voice ->
          P_voice.leave old_voice;
          Eio.Mutex.use_rw ~protect:true c.voice_connections_mutex (fun () ->
              Hashtbl.remove c.voice_connections guild_id)
      | None -> ());
      let voice =
        P_voice.create ~sw ~net ~clock ~user_id ~session_id:None ~guild_id
          ~channel_id ~self_mute ~self_deaf ~send_gateway ()
      in
      Eio.Mutex.use_rw ~protect:true c.voice_connections_mutex (fun () ->
          Hashtbl.replace c.voice_connections guild_id voice);
      Discord_private.P_shard.voice_state_update shard ~guild_id
        ~channel_id:(Some channel_id) ~self_mute ~self_deaf;
      voice

    let leave_voice (c : t) (voice : Voice.t) : unit =
      let guild_id = Voice.guild_id voice in
      P_voice.leave voice;
      Eio.Mutex.use_rw ~protect:true c.voice_connections_mutex (fun () ->
          Hashtbl.remove c.voice_connections guild_id)

    let route_voice_event (c : t) (event : Discord_private.P_event.t)
        (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      match event with
      | Discord_private.P_event.Voice_state_update -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "user_id" |> to_string_option )
          with
          | Some guild_id, Some user_id -> (
              match voice_connection c ~guild_id with
              | Some voice -> (
                  let channel_id =
                    json |> member "channel_id" |> to_string_option
                  in
                  P_voice.on_user_update voice ~user_id ~channel_id;
                  match
                    (json |> member "session_id" |> to_string_option, c.user)
                  with
                  | Some session_id, Some user when User.id user = user_id ->
                      P_voice.on_session voice session_id
                  | _ -> ())
              | None -> ())
          | _ -> ())
      | Discord_private.P_event.Voice_server_update -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "token" |> to_string_option,
              json |> member "endpoint" |> to_string_option )
          with
          | Some guild_id, Some token, Some endpoint when endpoint <> "" -> (
              match voice_connection c ~guild_id with
              | Some voice -> P_voice.on_server voice ~token ~endpoint
              | None -> ())
          | _ -> ())
      | _ -> ()

    let entitlement (c : t) (id : string) : Entitlement.t option =
      Eio.Mutex.use_ro c.entitlements_mutex (fun () ->
          Hashtbl.find_opt c.entitlements id)

    let subscription (c : t) (id : string) : Subscription.t option =
      Eio.Mutex.use_ro c.subscriptions_mutex (fun () ->
          Hashtbl.find_opt c.subscriptions id)

    let soundboard_sound (c : t) ~(guild_id : string) ~(sound_id : string) :
        Soundboard_sound.t option =
      Eio.Mutex.use_ro c.soundboard_sounds_mutex (fun () ->
          Hashtbl.find_opt c.soundboard_sounds (guild_id, sound_id))

    let user (c : t) : User.t option = c.user
    let application (c : t) : Application.t option = c.application

    let rest (c : t) : Rest.t =
      match c.rest with Some r -> r | None -> failwith "client: not started"

    let fetch_application (c : t) : Application.t =
      let application = Application.fetch (rest c) in
      c.application <- Some application;
      application

    let edit_self (c : t) ?username ?avatar ?banner () : User.t =
      let user = User.edit_self (rest c) ?username ?avatar ?banner () in
      c.user <- Some user;
      user

    let set_presence (c : t) ~(status : status) ?(activity : activity option)
        ?(afk = false) () : unit =
      if not (is_ready c) then failwith "client: not ready";
      let activities =
        match activity with
        | Some activity -> [ Presence.activity_to_yojson activity ]
        | None -> []
      in
      let status = Presence.status_to_string status in
      let shards =
        Eio.Mutex.use_ro c.shards_mutex (fun () ->
            Hashtbl.fold (fun _ shard acc -> shard :: acc) c.shards [])
      in
      List.iter
        (fun shard ->
          Discord_private.P_shard.presence_update shard ~status ~activities ~afk
            ~since:None)
        shards

    let clear_presence (c : t) : unit = set_presence c ~status:Online ()

    let compare_snowflake (a : string) (b : string) : int =
      let by_length = Int.compare (String.length a) (String.length b) in
      if by_length = 0 then String.compare a b else by_length

    let guilds (c : t) : Guild.t list =
      let guilds =
        Eio.Mutex.use_ro c.guilds_mutex (fun () ->
            Hashtbl.fold (fun _ g acc -> g :: acc) c.guilds [])
      in
      List.sort (fun a b -> compare_snowflake (Guild.id a) (Guild.id b)) guilds

    let channels (c : t) ~(guild_id : string) : Channel.t list =
      let channels =
        Eio.Mutex.use_ro c.channels_mutex (fun () ->
            Hashtbl.fold
              (fun _ ch acc ->
                match Channel.guild_id ch with
                | Some g when g = guild_id -> ch :: acc
                | _ -> acc)
              c.channels [])
      in
      List.sort
        (fun a b -> compare_snowflake (Channel.id a) (Channel.id b))
        channels

    let members (c : t) ~(guild_id : string) : Member.t list =
      let members =
        Eio.Mutex.use_ro c.members_mutex (fun () ->
            Hashtbl.fold
              (fun (g, _) m acc -> if g = guild_id then m :: acc else acc)
              c.members [])
      in
      List.sort
        (fun a b ->
          compare_snowflake (User.id (Member.user a)) (User.id (Member.user b)))
        members

    let messages (c : t) ~(channel_id : string) : Message.t list =
      let messages =
        Eio.Mutex.use_ro c.messages_mutex (fun () ->
            Hashtbl.fold
              (fun (cid, _) m acc -> if cid = channel_id then m :: acc else acc)
              c.messages [])
      in
      List.sort
        (fun a b -> compare_snowflake (Message.id b) (Message.id a))
        messages

    let decode_error_limit = 5

    let emit_log (handlers : (t -> Event_payload.Log.t -> unit) list Atomic.t)
        (c : t) (source : Event_payload.Log.source) (message : string) : unit =
      let payload : Event_payload.Log.t = { source; message } in
      List.iter
        (fun handler ->
          try handler c payload with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> prerr_endline ("log handler error: " ^ Printexc.to_string exn))
        (Atomic.get handlers)

    let log_decode_error (c : t) (name : string) (msg : string) : unit =
      let rec log () =
        let logged = Atomic.get c.decode_errors in
        let same_name =
          List.filter (fun (event, _) -> String.equal event name) logged
        in
        if List.exists (fun (_, error) -> String.equal error msg) same_name then
          ()
        else if List.length same_name >= decode_error_limit then ()
        else if
          Atomic.compare_and_set c.decode_errors logged ((name, msg) :: logged)
        then begin
          prerr_endline (name ^ " decode failed: " ^ msg);
          emit_log c.warn_handlers c Event_payload.Log.Gateway
            (name ^ " decode failed: " ^ msg)
        end
        else log ()
      in
      log ()

    let key_order_compact (order : key_order)
        (table : (string * string, 'a) Hashtbl.t) : unit =
      let kept = Queue.create () in
      let seen = Hashtbl.create 0 in
      Queue.iter
        (fun key ->
          if Hashtbl.mem table key && not (Hashtbl.mem seen key) then begin
            Hashtbl.replace seen key ();
            Queue.push key kept
          end)
        order;
      Queue.clear order;
      Queue.transfer kept order

    let key_order_slack = 32

    let key_order_push (order : key_order)
        (table : (string * string, 'a) Hashtbl.t) (key : string * string) : unit
        =
      if Queue.length order > Hashtbl.length table + key_order_slack then
        key_order_compact order table;
      Queue.push key order

    let evict_table_locked (table : (string * string, 'a) Hashtbl.t)
        (order : key_order) (limit : int option) : unit =
      match limit with
      | None -> ()
      | Some limit ->
          let limit = max 0 limit in
          let rec evict () =
            if Hashtbl.length table > limit && not (Queue.is_empty order) then begin
              let key = Queue.pop order in
              if Hashtbl.mem table key then Hashtbl.remove table key;
              evict ()
            end
          in
          evict ()

    let put_channel (c : t) (ch : Channel.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.channels_mutex (fun () ->
          Hashtbl.replace c.channels (Channel.id ch) ch)

    let update_channel_last_message_id (c : t) (channel_id : string)
        (message_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.channels_mutex (fun () ->
          match Hashtbl.find_opt c.channels channel_id with
          | Some channel ->
              Hashtbl.replace c.channels channel_id
                (Channel.with_last_message_id channel message_id)
          | None -> ())

    let put_guild_channels (c : t) (name : string) (guild_id : string)
        (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      match json |> member "channels" with
      | `List channels ->
          List.iter
            (fun channel ->
              let channel =
                match channel with
                | `Assoc fields ->
                    `Assoc
                      (("guild_id", `String guild_id)
                      :: List.remove_assoc "guild_id" fields)
                | _ -> channel
              in
              match Channel.of_yojson channel with
              | Ok ch -> put_channel c ch
              | Error msg -> log_decode_error c name msg)
            channels
      | _ -> ()

    let remove_channel (c : t) (cid : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.channels_mutex (fun () ->
          Hashtbl.remove c.channels cid)

    let put_member (c : t) (guild_id : string) (user_id : string) (m : Member.t)
        : unit =
      let key = (guild_id, user_id) in
      Eio.Mutex.use_rw ~protect:true c.members_mutex (fun () ->
          let present = Hashtbl.mem c.members key in
          Hashtbl.replace c.members key m;
          if not present then key_order_push c.member_order c.members key;
          evict_table_locked c.members c.member_order
            (cache_options c).member_limit)

    let remove_member (c : t) (guild_id : string) (user_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.members_mutex (fun () ->
          Hashtbl.remove c.members (guild_id, user_id))

    let put_presence (c : t) (guild_id : string) (user_id : string)
        (p : Presence.t) : unit =
      let key = (guild_id, user_id) in
      Eio.Mutex.use_rw ~protect:true c.presences_mutex (fun () ->
          let present = Hashtbl.mem c.presences key in
          Hashtbl.replace c.presences key p;
          if not present then key_order_push c.presence_order c.presences key;
          evict_table_locked c.presences c.presence_order
            (cache_options c).presence_limit)

    let remove_message_order (c : t) (channel_id : string) (message_id : string)
        : unit =
      match Hashtbl.find_opt c.message_order channel_id with
      | None -> ()
      | Some order ->
          let kept = Queue.create () in
          Queue.iter
            (fun id -> if id <> message_id then Queue.push id kept)
            order;
          if Queue.is_empty kept then Hashtbl.remove c.message_order channel_id
          else Hashtbl.replace c.message_order channel_id kept

    let put_message (c : t) (m : Message.t) : string list =
      Eio.Mutex.use_rw ~protect:true c.messages_mutex (fun () ->
          let channel_id = Message.channel_id m in
          let message_id = Message.id m in
          let existing = Hashtbl.mem c.messages (channel_id, message_id) in
          Hashtbl.replace c.messages (channel_id, message_id) m;
          if existing then []
          else begin
            let order =
              match Hashtbl.find_opt c.message_order channel_id with
              | Some order -> order
              | None ->
                  let order = Queue.create () in
                  Hashtbl.replace c.message_order channel_id order;
                  order
            in
            Queue.push message_id order;
            let evicted = ref [] in
            let limit = max 0 (cache_options c).message_limit in
            while Queue.length order > limit do
              let evicted_id = Queue.pop order in
              Hashtbl.remove c.messages (channel_id, evicted_id);
              evicted := evicted_id :: !evicted
            done;
            List.rev !evicted
          end)

    let remove_message (c : t) (channel_id : string) (message_id : string) :
        unit =
      Eio.Mutex.use_rw ~protect:true c.messages_mutex (fun () ->
          Hashtbl.remove c.messages (channel_id, message_id);
          remove_message_order c channel_id message_id)

    let put_user (c : t) (u : User.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.users_mutex (fun () ->
          Hashtbl.replace c.users (User.id u) u)

    let put_role (c : t) (guild_id : string) (r : Role.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.roles_mutex (fun () ->
          Hashtbl.replace c.roles (guild_id, Role.id r) r)

    let remove_role (c : t) (guild_id : string) (role_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.roles_mutex (fun () ->
          Hashtbl.remove c.roles (guild_id, role_id))

    let put_reaction (c : t) (r : Reaction.t) : unit =
      let key = (Reaction.message_id r, Reaction.emoji_identifier r) in
      Eio.Mutex.use_rw ~protect:true c.reactions_mutex (fun () ->
          let present = Hashtbl.mem c.reactions key in
          Hashtbl.replace c.reactions key r;
          if not present then key_order_push c.reaction_order c.reactions key;
          evict_table_locked c.reactions c.reaction_order
            (cache_options c).reaction_limit)

    let remove_reaction (c : t) ~(message_id : string) ~(emoji : string) : unit
        =
      Eio.Mutex.use_rw ~protect:true c.reactions_mutex (fun () ->
          Hashtbl.remove c.reactions (message_id, emoji))

    let drop_reactions (c : t) (message_ids : string list) : unit =
      Eio.Mutex.use_rw ~protect:true c.reactions_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (message_id, _) r ->
              if List.mem message_id message_ids then None else Some r)
            c.reactions)

    let sweep_messages (c : t) (limit : int) : int =
      let evicted =
        Eio.Mutex.use_rw ~protect:true c.messages_mutex (fun () ->
            let limit = max 0 limit in
            let evicted = ref [] in
            Hashtbl.iter
              (fun channel_id order ->
                while Queue.length order > limit do
                  let message_id = Queue.pop order in
                  if Hashtbl.mem c.messages (channel_id, message_id) then begin
                    Hashtbl.remove c.messages (channel_id, message_id);
                    evicted := message_id :: !evicted
                  end
                done)
              c.message_order;
            !evicted)
      in
      drop_reactions c evicted;
      List.length evicted

    let sweep_table (mutex : Eio.Mutex.t)
        (table : (string * string, 'a) Hashtbl.t) (order : key_order)
        (limit : int option) : int =
      match limit with
      | None -> 0
      | Some limit ->
          Eio.Mutex.use_rw ~protect:true mutex (fun () ->
              let before = Hashtbl.length table in
              evict_table_locked table order (Some limit);
              before - Hashtbl.length table)

    let sweep (c : t) : int =
      let options = cache_options c in
      sweep_messages c options.message_limit
      + sweep_table c.members_mutex c.members c.member_order
          options.member_limit
      + sweep_table c.presences_mutex c.presences c.presence_order
          options.presence_limit
      + sweep_table c.reactions_mutex c.reactions c.reaction_order
          options.reaction_limit
      + sweep_table c.thread_members_mutex c.thread_members
          c.thread_member_order options.thread_member_limit
      + sweep_table c.voice_states_mutex c.voice_states c.voice_state_order
          options.voice_state_limit

    let set_cache_options (c : t) (options : cache_options) : unit =
      c.cache_options <- options;
      ignore (sweep c)

    let update_cache_options (c : t) (f : cache_options -> cache_options) : unit
        =
      set_cache_options c (f (cache_options c))

    let reactions_for_message (c : t) (message_id : string) : Reaction.t list =
      Eio.Mutex.use_ro c.reactions_mutex (fun () ->
          Hashtbl.fold
            (fun (id, _) reaction acc ->
              if id = message_id then reaction :: acc else acc)
            c.reactions [])

    let sync_message_reactions (c : t) ~(channel_id : string)
        ~(message_id : string) : unit =
      let reactions = reactions_for_message c message_id in
      Eio.Mutex.use_rw ~protect:true c.messages_mutex (fun () ->
          match Hashtbl.find_opt c.messages (channel_id, message_id) with
          | Some message ->
              Hashtbl.replace c.messages (channel_id, message_id)
                { message with reactions }
          | None -> ())

    let cache_message (c : t) (m : Message.t) : unit =
      let evicted = put_message c m in
      drop_reactions c evicted

    let refresh_message_reactions (c : t) (m : Message.t) : unit =
      drop_reactions c [ Message.id m ];
      List.iter (put_reaction c) (Message.reactions m)

    let put_thread_member (c : t) (thread_id : string) (tm : Thread_member.t) :
        unit =
      match Thread_member.user_id tm with
      | Some user_id ->
          let key = (thread_id, user_id) in
          Eio.Mutex.use_rw ~protect:true c.thread_members_mutex (fun () ->
              let present = Hashtbl.mem c.thread_members key in
              Hashtbl.replace c.thread_members key tm;
              if not present then
                key_order_push c.thread_member_order c.thread_members key;
              evict_table_locked c.thread_members c.thread_member_order
                (cache_options c).thread_member_limit)
      | None -> ()

    let remove_thread_member (c : t) (thread_id : string) (user_id : string) :
        unit =
      Eio.Mutex.use_rw ~protect:true c.thread_members_mutex (fun () ->
          Hashtbl.remove c.thread_members (thread_id, user_id))

    let put_scheduled_event (c : t) (e : Guild_scheduled_event.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.scheduled_events_mutex (fun () ->
          Hashtbl.replace c.scheduled_events
            (Guild_scheduled_event.guild_id e, Guild_scheduled_event.id e)
            e)

    let remove_scheduled_event (c : t) (guild_id : string) (event_id : string) :
        unit =
      Eio.Mutex.use_rw ~protect:true c.scheduled_events_mutex (fun () ->
          Hashtbl.remove c.scheduled_events (guild_id, event_id))

    let put_stage_instance (c : t) (s : Stage_instance.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.stage_instances_mutex (fun () ->
          Hashtbl.replace c.stage_instances
            (Stage_instance.guild_id s, Stage_instance.channel_id s)
            s)

    let remove_stage_instance (c : t) (guild_id : string) (channel_id : string)
        : unit =
      Eio.Mutex.use_rw ~protect:true c.stage_instances_mutex (fun () ->
          Hashtbl.remove c.stage_instances (guild_id, channel_id))

    let put_auto_moderation_rule (c : t) (r : Auto_moderation.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.auto_moderation_rules_mutex (fun () ->
          Hashtbl.replace c.auto_moderation_rules
            (Auto_moderation.guild_id r, Auto_moderation.id r)
            r)

    let remove_auto_moderation_rule (c : t) (guild_id : string)
        (rule_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.auto_moderation_rules_mutex (fun () ->
          Hashtbl.remove c.auto_moderation_rules (guild_id, rule_id))

    let put_integration (c : t) (guild_id : string) (i : Integration.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.integrations_mutex (fun () ->
          Hashtbl.replace c.integrations (guild_id, Integration.id i) i)

    let remove_integration (c : t) (guild_id : string) (integration_id : string)
        : unit =
      Eio.Mutex.use_rw ~protect:true c.integrations_mutex (fun () ->
          Hashtbl.remove c.integrations (guild_id, integration_id))

    let put_voice_state (c : t) (guild_id : string) (user_id : string)
        (v : Voice_state.t) : unit =
      let key = (guild_id, user_id) in
      Eio.Mutex.use_rw ~protect:true c.voice_states_mutex (fun () ->
          let present = Hashtbl.mem c.voice_states key in
          Hashtbl.replace c.voice_states key v;
          if not present then
            key_order_push c.voice_state_order c.voice_states key;
          evict_table_locked c.voice_states c.voice_state_order
            (cache_options c).voice_state_limit)

    let put_entitlement (c : t) (e : Entitlement.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.entitlements_mutex (fun () ->
          Hashtbl.replace c.entitlements (Entitlement.id e) e)

    let remove_entitlement (c : t) (id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.entitlements_mutex (fun () ->
          Hashtbl.remove c.entitlements id)

    let put_subscription (c : t) (s : Subscription.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.subscriptions_mutex (fun () ->
          Hashtbl.replace c.subscriptions (Subscription.id s) s)

    let remove_subscription (c : t) (id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.subscriptions_mutex (fun () ->
          Hashtbl.remove c.subscriptions id)

    let put_soundboard_sound (c : t) (s : Soundboard_sound.t) : unit =
      match Soundboard_sound.guild_id s with
      | Some guild_id ->
          Eio.Mutex.use_rw ~protect:true c.soundboard_sounds_mutex (fun () ->
              Hashtbl.replace c.soundboard_sounds
                (guild_id, Soundboard_sound.sound_id s)
                s)
      | None -> ()

    let remove_soundboard_sound (c : t) (guild_id : string) (sound_id : string)
        : unit =
      Eio.Mutex.use_rw ~protect:true c.soundboard_sounds_mutex (fun () ->
          Hashtbl.remove c.soundboard_sounds (guild_id, sound_id))

    let put_soundboard_sounds (c : t) (guild_id : string)
        (sounds : Soundboard_sound.t list) : unit =
      let sound_ids = List.map Soundboard_sound.sound_id sounds in
      Eio.Mutex.use_rw ~protect:true c.soundboard_sounds_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, sound_id) s ->
              if g = guild_id && not (List.mem sound_id sound_ids) then None
              else Some s)
            c.soundboard_sounds;
          List.iter
            (fun sound ->
              Hashtbl.replace c.soundboard_sounds
                (guild_id, Soundboard_sound.sound_id sound)
                sound)
            sounds)

    let drop_guild_voice_states (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.voice_states_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) v -> if g = guild_id then None else Some v)
            c.voice_states)

    let drop_guild_soundboard_sounds (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.soundboard_sounds_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) s -> if g = guild_id then None else Some s)
            c.soundboard_sounds)

    let fetch_channel (c : t) (id : string) : Channel.t =
      match channel c id with
      | Some ch -> ch
      | None ->
          let ch = Channel.fetch (rest c) id in
          put_channel c ch;
          ch

    let fetch_guild (c : t) (id : string) : Guild.t =
      match guild c id with
      | Some g -> g
      | None ->
          let g = Guild.fetch (rest c) id in
          Eio.Mutex.use_rw ~protect:true c.guilds_mutex (fun () ->
              Hashtbl.replace c.guilds (Guild.id g) g);
          g

    let fetch_member (c : t) ~(guild_id : string) ~(user_id : string) : Member.t
        =
      match member c ~guild_id ~user_id with
      | Some m -> m
      | None ->
          let m = Member.fetch (rest c) ~guild_id ~user_id in
          put_member c guild_id (User.id (Member.user m)) m;
          m

    let channel_ids_for_guild (c : t) (guild_id : string) : string list =
      Eio.Mutex.use_ro c.channels_mutex (fun () ->
          Hashtbl.fold
            (fun channel_id ch acc ->
              match Channel.guild_id ch with
              | Some g when g = guild_id -> channel_id :: acc
              | _ -> acc)
            c.channels [])

    let drop_guild_channels (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.channels_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun _ ch ->
              match Channel.guild_id ch with
              | Some g when g = guild_id -> None
              | _ -> Some ch)
            c.channels)

    let drop_guild_members (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.members_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) m -> if g = guild_id then None else Some m)
            c.members)

    let drop_guild_presences (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.presences_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) p -> if g = guild_id then None else Some p)
            c.presences)

    let drop_guild_roles (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.roles_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) r -> if g = guild_id then None else Some r)
            c.roles)

    let drop_guild_scheduled_events (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.scheduled_events_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) e -> if g = guild_id then None else Some e)
            c.scheduled_events)

    let drop_guild_stage_instances (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.stage_instances_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) s -> if g = guild_id then None else Some s)
            c.stage_instances)

    let drop_guild_auto_moderation_rules (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.auto_moderation_rules_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) r -> if g = guild_id then None else Some r)
            c.auto_moderation_rules)

    let drop_guild_integrations (c : t) (guild_id : string) : unit =
      Eio.Mutex.use_rw ~protect:true c.integrations_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, _) i -> if g = guild_id then None else Some i)
            c.integrations)

    let drop_guild_thread_members (c : t) (thread_ids : string list) : unit =
      Eio.Mutex.use_rw ~protect:true c.thread_members_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (thread_id, _) tm ->
              if List.mem thread_id thread_ids then None else Some tm)
            c.thread_members)

    let drop_channel_messages (c : t) (channel_id : string) : string list =
      Eio.Mutex.use_rw ~protect:true c.messages_mutex (fun () ->
          let message_ids =
            Hashtbl.fold
              (fun (cid, message_id) _ acc ->
                if cid = channel_id then message_id :: acc else acc)
              c.messages []
          in
          List.iter
            (fun message_id ->
              Hashtbl.remove c.messages (channel_id, message_id))
            message_ids;
          Hashtbl.remove c.message_order channel_id;
          message_ids)

    let string_set (items : 'a list) (id : 'a -> string) : String_set.t =
      List.fold_left
        (fun set item -> String_set.add (id item) set)
        String_set.empty items

    let json_string_set (json : Yojson.Safe.t) (field : string)
        (id_field : string) : String_set.t =
      let open Yojson.Safe.Util in
      match json |> member field with
      | `List items ->
          List.fold_left
            (fun set item ->
              match item |> member id_field |> to_string_option with
              | Some id -> String_set.add id set
              | None -> set)
            String_set.empty items
      | _ -> String_set.empty

    let json_has_list (json : Yojson.Safe.t) (field : string) : bool =
      let open Yojson.Safe.Util in
      match json |> member field with `List _ -> true | _ -> false

    let drop_guild_messages (c : t) (channel_ids : string list) : string list =
      let channel_ids = string_set channel_ids (fun id -> id) in
      Eio.Mutex.use_rw ~protect:true c.messages_mutex (fun () ->
          let message_ids =
            Hashtbl.fold
              (fun (channel_id, message_id) _ acc ->
                if String_set.mem channel_id channel_ids then message_id :: acc
                else acc)
              c.messages []
          in
          Hashtbl.filter_map_inplace
            (fun (channel_id, _) m ->
              if String_set.mem channel_id channel_ids then None else Some m)
            c.messages;
          String_set.iter
            (fun channel_id -> Hashtbl.remove c.message_order channel_id)
            channel_ids;
          message_ids)

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List l ->
          List.filter_map (function `String s -> Some s | _ -> None) l
      | _ -> []

    let decode_list (c : t) (name : string)
        (of_yojson : Yojson.Safe.t -> ('a, string) result)
        (json : Yojson.Safe.t) (field : string) : 'a list =
      let open Yojson.Safe.Util in
      match json |> member field with
      | `List items ->
          List.filter_map
            (fun item ->
              match of_yojson item with
              | Ok value -> Some value
              | Error msg ->
                  log_decode_error c name msg;
                  None)
            items
      | _ -> []

    let decode_list_opt (c : t) (name : string)
        (of_yojson : Yojson.Safe.t -> ('a, string) result)
        (json : Yojson.Safe.t) (field : string) : 'a list option =
      let open Yojson.Safe.Util in
      match json |> member field with
      | `List _ -> Some (decode_list c name of_yojson json field)
      | _ -> None

    let filter_guild_channels (c : t) (guild_id : string)
        (present : String_set.t) : unit =
      Eio.Mutex.use_rw ~protect:true c.channels_mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun channel_id channel ->
              if
                Channel.guild_id channel = Some guild_id
                && not (String_set.mem channel_id present)
              then None
              else Some channel)
            c.channels)

    let filter_guild_table (mutex : Eio.Mutex.t)
        (table : (string * string, 'a) Hashtbl.t) ~(guild_id : string)
        (present : String_set.t) : unit =
      Eio.Mutex.use_rw ~protect:true mutex (fun () ->
          Hashtbl.filter_map_inplace
            (fun (g, id) value ->
              if g = guild_id && not (String_set.mem id present) then None
              else Some value)
            table)

    let reconcile_guild (c : t) (g : Guild.t) (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      let guild_id = Guild.id g in
      let channels =
        string_set (Guild.channels g @ Guild.threads g) Channel.id
      in
      let members =
        string_set (Guild.members g) (fun member ->
            User.id (Member.user member))
      in
      let presences =
        string_set (Guild.presences g) (fun presence ->
            User.id (Presence.user presence))
      in
      let roles = string_set (Guild.roles g) Role.id in
      let scheduled_events =
        string_set (Guild.scheduled_events g) Guild_scheduled_event.id
      in
      let stage_instances =
        string_set (Guild.stage_instances g) Stage_instance.channel_id
      in
      let auto_moderation_rules =
        json_string_set json "auto_moderation_rules" "id"
      in
      let integrations = json_string_set json "integrations" "id" in
      let voice_states = json_string_set json "voice_states" "user_id" in
      let soundboard_sounds =
        json_string_set json "soundboard_sounds" "sound_id"
      in
      let large = json |> member "large" |> to_bool_option in
      let member_lists_are_complete =
        large = Some false && Intent.has_any c.intents Intent.guild_presences
      in
      filter_guild_channels c guild_id channels;
      if member_lists_are_complete then begin
        if json_has_list json "members" then
          filter_guild_table c.members_mutex c.members ~guild_id members;
        if json_has_list json "presences" then
          filter_guild_table c.presences_mutex c.presences ~guild_id presences
      end;
      filter_guild_table c.roles_mutex c.roles ~guild_id roles;
      filter_guild_table c.scheduled_events_mutex c.scheduled_events ~guild_id
        scheduled_events;
      filter_guild_table c.stage_instances_mutex c.stage_instances ~guild_id
        stage_instances;
      if json_has_list json "auto_moderation_rules" then
        filter_guild_table c.auto_moderation_rules_mutex c.auto_moderation_rules
          ~guild_id auto_moderation_rules;
      if json_has_list json "integrations" then
        filter_guild_table c.integrations_mutex c.integrations ~guild_id
          integrations;
      filter_guild_table c.voice_states_mutex c.voice_states ~guild_id
        voice_states;
      filter_guild_table c.soundboard_sounds_mutex c.soundboard_sounds ~guild_id
        soundboard_sounds

    let cache_event (c : t) (event : Discord_private.P_event.t)
        (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      let name = Discord_private.P_event.to_string event in
      let decode of_yojson on_ok =
        match of_yojson json with
        | Ok v -> on_ok v
        | Error msg -> log_decode_error c name msg
      in
      let cache_guild (g : Guild.t) : unit =
        let guild_id = Guild.id g in
        Eio.Mutex.use_rw ~protect:true c.guilds_mutex (fun () ->
            Hashtbl.replace c.guilds guild_id g);
        put_guild_channels c name guild_id json;
        List.iter (put_channel c) (Guild.threads g);
        List.iter (put_role c guild_id) (Guild.roles g);
        List.iter (put_scheduled_event c) (Guild.scheduled_events g);
        List.iter (put_stage_instance c) (Guild.stage_instances g);
        List.iter
          (fun m ->
            put_member c guild_id (User.id (Member.user m)) m;
            put_user c (Member.user m))
          (Guild.members g);
        List.iter
          (fun p ->
            put_presence c guild_id (User.id (Presence.user p)) p;
            put_user c (Presence.user p))
          (Guild.presences g)
      in
      match event with
      | Discord_private.P_event.Ready -> (
          match User.of_yojson (json |> member "user") with
          | Ok u -> put_user c u
          | Error msg -> log_decode_error c name msg)
      | Discord_private.P_event.Guild_create
        when json |> member "unavailable" |> to_bool_option = Some true ->
          ()
      | Discord_private.P_event.Guild_create ->
          decode Guild.of_yojson (fun g ->
              cache_guild g;
              reconcile_guild c g json)
      | Discord_private.P_event.Guild_update -> (
          match json |> member "id" |> to_string_option with
          | Some guild_id -> (
              match guild c guild_id with
              | Some old -> decode (Guild.merge old) cache_guild
              | None -> decode Guild.of_yojson cache_guild)
          | None -> ())
      | Discord_private.P_event.Guild_delete -> (
          match json |> member "id" |> to_string_option with
          | Some guild_id ->
              let unavailable =
                json |> member "unavailable" |> to_bool_option
                |> Option.value ~default:false
              in
              if not unavailable then begin
                let channel_ids = channel_ids_for_guild c guild_id in
                Eio.Mutex.use_rw ~protect:true c.guilds_mutex (fun () ->
                    Hashtbl.remove c.guilds guild_id);
                drop_guild_channels c guild_id;
                drop_guild_members c guild_id;
                drop_guild_presences c guild_id;
                drop_guild_roles c guild_id;
                drop_guild_scheduled_events c guild_id;
                drop_guild_stage_instances c guild_id;
                drop_guild_auto_moderation_rules c guild_id;
                drop_guild_integrations c guild_id;
                drop_guild_voice_states c guild_id;
                drop_guild_soundboard_sounds c guild_id;
                drop_guild_thread_members c channel_ids;
                let message_ids = drop_guild_messages c channel_ids in
                drop_reactions c message_ids
              end
          | None -> ())
      | Discord_private.P_event.Guild_emojis_update -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> (
              match guild c guild_id with
              | Some g -> (
                  match
                    decode_list_opt c name Emoji.of_yojson json "emojis"
                  with
                  | Some emojis ->
                      let g = Guild.with_emojis g emojis in
                      Eio.Mutex.use_rw ~protect:true c.guilds_mutex (fun () ->
                          Hashtbl.replace c.guilds guild_id g)
                  | None -> ())
              | None -> ())
          | None -> ())
      | Discord_private.P_event.Guild_stickers_update -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> (
              match guild c guild_id with
              | Some g -> (
                  match
                    decode_list_opt c name Sticker.of_yojson json "stickers"
                  with
                  | Some stickers ->
                      let g = Guild.with_stickers g stickers in
                      Eio.Mutex.use_rw ~protect:true c.guilds_mutex (fun () ->
                          Hashtbl.replace c.guilds guild_id g)
                  | None -> ())
              | None -> ())
          | None -> ())
      | Discord_private.P_event.Channel_create
      | Discord_private.P_event.Channel_update ->
          decode Channel.of_yojson (put_channel c)
      | Discord_private.P_event.Thread_create ->
          decode Channel.of_yojson (fun ch ->
              put_channel c ch;
              match json |> member "member" with
              | `Null -> ()
              | member_json -> (
                  match Thread_member.of_yojson member_json with
                  | Ok tm -> put_thread_member c (Channel.id ch) tm
                  | Error msg -> log_decode_error c name msg))
      | Discord_private.P_event.Thread_update ->
          decode Channel.of_yojson (put_channel c)
      | Discord_private.P_event.Channel_delete
      | Discord_private.P_event.Thread_delete -> (
          match json |> member "id" |> to_string_option with
          | Some cid ->
              remove_channel c cid;
              drop_guild_thread_members c [ cid ];
              let message_ids = drop_channel_messages c cid in
              drop_reactions c message_ids
          | None -> ())
      | Discord_private.P_event.Guild_member_add
      | Discord_private.P_event.Guild_member_update -> (
          match Member.of_yojson json with
          | Ok m -> (
              match json |> member "guild_id" |> to_string_option with
              | Some guild_id ->
                  put_member c guild_id (User.id (Member.user m)) m;
                  put_user c (Member.user m)
              | None -> ())
          | Error msg -> log_decode_error c name msg)
      | Discord_private.P_event.Guild_members_chunk -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> (
              match json |> member "members" with
              | `List members ->
                  List.iter
                    (fun member_json ->
                      match Member.of_yojson member_json with
                      | Ok m ->
                          put_member c guild_id (User.id (Member.user m)) m;
                          put_user c (Member.user m)
                      | Error msg -> log_decode_error c name msg)
                    members
              | _ -> ())
          | None -> ())
      | Discord_private.P_event.Guild_member_remove -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> (
              match
                json |> member "user" |> member "id" |> to_string_option
              with
              | Some user_id -> remove_member c guild_id user_id
              | None -> ())
          | None -> ())
      | Discord_private.P_event.Presence_update -> (
          match Presence.of_yojson json with
          | Ok p ->
              (match Presence.guild_id p with
              | Some guild_id ->
                  put_presence c guild_id (User.id (Presence.user p)) p
              | None -> ());
              put_user c (Presence.user p)
          | Error msg -> log_decode_error c name msg)
      | Discord_private.P_event.Message_update
      | Discord_private.P_event.Message_delete
      | Discord_private.P_event.Message_delete_bulk ->
          ()
      | Discord_private.P_event.Guild_role_create
      | Discord_private.P_event.Guild_role_update -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "role" )
          with
          | Some guild_id, role_json -> (
              match Role.of_yojson role_json with
              | Ok r -> put_role c guild_id r
              | Error msg -> log_decode_error c name msg)
          | _ -> ())
      | Discord_private.P_event.Guild_role_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "role_id" |> to_string_option )
          with
          | Some guild_id, Some role_id -> remove_role c guild_id role_id
          | _ -> ())
      | Discord_private.P_event.Guild_scheduled_event_create
      | Discord_private.P_event.Guild_scheduled_event_update ->
          decode Guild_scheduled_event.of_yojson (put_scheduled_event c)
      | Discord_private.P_event.Guild_scheduled_event_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "id" |> to_string_option )
          with
          | Some guild_id, Some event_id ->
              remove_scheduled_event c guild_id event_id
          | _ -> ())
      | Discord_private.P_event.Stage_instance_create
      | Discord_private.P_event.Stage_instance_update ->
          decode Stage_instance.of_yojson (put_stage_instance c)
      | Discord_private.P_event.Stage_instance_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "channel_id" |> to_string_option )
          with
          | Some guild_id, Some channel_id ->
              remove_stage_instance c guild_id channel_id
          | _ -> ())
      | Discord_private.P_event.Auto_moderation_rule_create
      | Discord_private.P_event.Auto_moderation_rule_update ->
          decode Auto_moderation.of_yojson (put_auto_moderation_rule c)
      | Discord_private.P_event.Auto_moderation_rule_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "id" |> to_string_option )
          with
          | Some guild_id, Some rule_id ->
              remove_auto_moderation_rule c guild_id rule_id
          | _ -> ())
      | Discord_private.P_event.Integration_create
      | Discord_private.P_event.Integration_update ->
          decode Integration.of_yojson (fun i ->
              let guild_id =
                match json |> member "guild_id" |> to_string_option with
                | Some guild_id -> Some guild_id
                | None -> Integration.guild_id i
              in
              match guild_id with
              | Some guild_id -> put_integration c guild_id i
              | None -> ())
      | Discord_private.P_event.Integration_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "id" |> to_string_option )
          with
          | Some guild_id, Some integration_id ->
              remove_integration c guild_id integration_id
          | _ -> ())
      | Discord_private.P_event.Thread_list_sync -> (
          (match json |> member "threads" with
          | `List threads ->
              List.iter
                (fun thread_json ->
                  match Channel.of_yojson thread_json with
                  | Ok channel -> put_channel c channel
                  | Error msg -> log_decode_error c name msg)
                threads
          | _ -> ());
          match json |> member "members" with
          | `List members ->
              List.iter
                (fun member_json ->
                  match Thread_member.of_yojson member_json with
                  | Ok tm -> (
                      match Thread_member.id tm with
                      | Some thread_id -> put_thread_member c thread_id tm
                      | None -> ())
                  | Error msg -> log_decode_error c name msg)
                members
          | _ -> ())
      | Discord_private.P_event.Thread_member_update -> (
          match Thread_member.of_yojson json with
          | Ok tm -> (
              match Thread_member.id tm with
              | Some thread_id -> put_thread_member c thread_id tm
              | None -> ())
          | Error msg -> log_decode_error c name msg)
      | Discord_private.P_event.Thread_members_update -> (
          match json |> member "id" |> to_string_option with
          | Some thread_id -> (
              let cache_members field =
                match json |> member field with
                | `List members ->
                    List.iter
                      (fun member_json ->
                        match Thread_member.of_yojson member_json with
                        | Ok tm -> put_thread_member c thread_id tm
                        | Error msg -> log_decode_error c name msg)
                      members
                | _ -> ()
              in
              cache_members "added_members";
              cache_members "members";
              match json |> member "removed_member_ids" with
              | `List user_ids ->
                  List.iter
                    (function
                      | `String user_id ->
                          remove_thread_member c thread_id user_id
                      | _ -> ())
                    user_ids
              | _ -> ())
          | None -> ())
      | Discord_private.P_event.User_update ->
          decode User.of_yojson (put_user c)
      | Discord_private.P_event.Message_reaction_add -> (
          match Emoji.of_yojson (json |> member "emoji") with
          | Error msg -> log_decode_error c name msg
          | Ok emoji -> (
              match
                ( json |> member "channel_id" |> to_string_option,
                  json |> member "message_id" |> to_string_option,
                  json |> member "user_id" |> to_string_option )
              with
              | Some channel_id, Some message_id, Some user_id ->
                  let burst =
                    json |> member "burst" |> to_bool_option
                    |> Option.value ~default:false
                  in
                  let burst_colors =
                    string_list (json |> member "burst_colors")
                  in
                  let is_me =
                    match c.user with
                    | Some u -> User.id u = user_id
                    | None -> false
                  in
                  Eio.Mutex.use_rw ~protect:true c.reactions_mutex (fun () ->
                      let key = (message_id, Emoji.identifier emoji) in
                      match Hashtbl.find_opt c.reactions key with
                      | Some r ->
                          let details = Reaction.count_details r in
                          let old_burst =
                            Reaction.Count_details.burst details
                          in
                          let old_normal =
                            Reaction.Count_details.normal details
                          in
                          let count_details =
                            if burst then
                              Reaction.Count_details.make ~burst:(old_burst + 1)
                                ~normal:old_normal
                            else
                              Reaction.Count_details.make ~burst:old_burst
                                ~normal:(old_normal + 1)
                          in
                          let burst_colors =
                            if burst then
                              List.fold_left
                                (fun colors color ->
                                  if List.mem color colors then colors
                                  else colors @ [ color ])
                                (Reaction.burst_colors r) burst_colors
                            else Reaction.burst_colors r
                          in
                          Hashtbl.replace c.reactions key
                            (Reaction.make ~channel_id ~message_id ~emoji
                               ~count:(Reaction.count r + 1)
                               ~me:(Reaction.me r || is_me)
                               ~count_details ~burst_colors
                               ~me_burst:
                                 (Reaction.me_burst r || (is_me && burst)))
                      | None ->
                          let count_details =
                            Reaction.Count_details.make
                              ~burst:(if burst then 1 else 0)
                              ~normal:(if burst then 0 else 1)
                          in
                          Hashtbl.replace c.reactions key
                            (Reaction.make ~channel_id ~message_id ~emoji
                               ~count:1 ~me:is_me ~count_details ~burst_colors
                               ~me_burst:(is_me && burst)));
                  sync_message_reactions c ~channel_id ~message_id
              | _ -> ()))
      | Discord_private.P_event.Message_reaction_remove -> (
          match Emoji.of_yojson (json |> member "emoji") with
          | Error msg -> log_decode_error c name msg
          | Ok emoji -> (
              match
                ( json |> member "channel_id" |> to_string_option,
                  json |> member "message_id" |> to_string_option )
              with
              | Some channel_id, Some message_id ->
                  let burst =
                    json |> member "burst" |> to_bool_option
                    |> Option.value ~default:false
                  in
                  let user_id = json |> member "user_id" |> to_string_option in
                  let is_me =
                    match (c.user, user_id) with
                    | Some u, Some id -> User.id u = id
                    | _ -> false
                  in
                  Eio.Mutex.use_rw ~protect:true c.reactions_mutex (fun () ->
                      let key = (message_id, Emoji.identifier emoji) in
                      match Hashtbl.find_opt c.reactions key with
                      | None -> ()
                      | Some r ->
                          let count = Reaction.count r in
                          if count <= 1 then Hashtbl.remove c.reactions key
                          else begin
                            let details = Reaction.count_details r in
                            let old_burst =
                              Reaction.Count_details.burst details
                            in
                            let old_normal =
                              Reaction.Count_details.normal details
                            in
                            let count_details =
                              if burst then
                                Reaction.Count_details.make
                                  ~burst:(max 0 (old_burst - 1))
                                  ~normal:old_normal
                              else
                                Reaction.Count_details.make ~burst:old_burst
                                  ~normal:(max 0 (old_normal - 1))
                            in
                            Hashtbl.replace c.reactions key
                              (Reaction.make ~channel_id:(Reaction.channel_id r)
                                 ~message_id ~emoji:(Reaction.emoji r)
                                 ~count:(count - 1)
                                 ~me:
                                   (if is_me && not burst then false
                                    else Reaction.me r)
                                 ~count_details
                                 ~burst_colors:(Reaction.burst_colors r)
                                 ~me_burst:
                                   (if is_me && burst then false
                                    else Reaction.me_burst r))
                          end);
                  sync_message_reactions c ~channel_id ~message_id
              | _ -> ()))
      | Discord_private.P_event.Message_reaction_remove_all -> (
          match
            ( json |> member "channel_id" |> to_string_option,
              json |> member "message_id" |> to_string_option )
          with
          | Some channel_id, Some message_id ->
              drop_reactions c [ message_id ];
              sync_message_reactions c ~channel_id ~message_id
          | _ -> ())
      | Discord_private.P_event.Message_reaction_remove_emoji -> (
          match Emoji.of_yojson (json |> member "emoji") with
          | Error msg -> log_decode_error c name msg
          | Ok emoji -> (
              match
                ( json |> member "channel_id" |> to_string_option,
                  json |> member "message_id" |> to_string_option )
              with
              | Some channel_id, Some message_id ->
                  remove_reaction c ~message_id ~emoji:(Emoji.identifier emoji);
                  sync_message_reactions c ~channel_id ~message_id
              | _ -> ()))
      | Discord_private.P_event.Voice_state_update -> (
          match Voice_state.of_yojson json with
          | Error msg -> log_decode_error c name msg
          | Ok voice_state -> (
              match Voice_state.guild_id voice_state with
              | Some guild_id ->
                  put_voice_state c guild_id
                    (Voice_state.user_id voice_state)
                    voice_state
              | None -> ()))
      | Discord_private.P_event.Entitlement_create
      | Discord_private.P_event.Entitlement_update ->
          decode Entitlement.of_yojson (put_entitlement c)
      | Discord_private.P_event.Entitlement_delete -> (
          match json |> member "id" |> to_string_option with
          | Some id -> remove_entitlement c id
          | None -> ())
      | Discord_private.P_event.Subscription_create
      | Discord_private.P_event.Subscription_update ->
          decode Subscription.of_yojson (put_subscription c)
      | Discord_private.P_event.Subscription_delete -> (
          match json |> member "id" |> to_string_option with
          | Some id -> remove_subscription c id
          | None -> ())
      | Discord_private.P_event.Guild_soundboard_sound_create
      | Discord_private.P_event.Guild_soundboard_sound_update ->
          decode Soundboard_sound.of_yojson (put_soundboard_sound c)
      | Discord_private.P_event.Guild_soundboard_sound_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "sound_id" |> to_string_option )
          with
          | Some guild_id, Some sound_id ->
              remove_soundboard_sound c guild_id sound_id
          | _ -> ())
      | Discord_private.P_event.Guild_soundboard_sounds_update -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id ->
              let sounds =
                match json |> member "soundboard_sounds" with
                | `List sounds ->
                    List.filter_map
                      (fun sound_json ->
                        match Soundboard_sound.of_yojson sound_json with
                        | Ok sound -> Some sound
                        | Error msg ->
                            log_decode_error c name msg;
                            None)
                      sounds
                | _ -> []
              in
              put_soundboard_sounds c guild_id sounds
          | None -> ())
      | _ -> ()

    let cache_message_update (c : t) (update : Message_update.t) : unit =
      match
        message c
          ~channel_id:(Message_update.channel_id update)
          ~message_id:(Message_update.id update)
      with
      | Some cached -> (
          let merged = P_message_update.apply cached update in
          cache_message c merged;
          match Message_update.reactions update with
          | None -> ()
          | Some _ -> refresh_message_reactions c merged)
      | None -> ()

    let cache_message_delete (c : t) ~(channel_id : string)
        ~(message_id : string) : unit =
      remove_message c channel_id message_id;
      drop_reactions c [ message_id ]

    let cache_message_delete_bulk (c : t) ~(channel_id : string)
        ~(ids : string list) : unit =
      List.iter (remove_message c channel_id) ids;
      drop_reactions c ids

    let snapshot_event (c : t) (event : Discord_private.P_event.t)
        (json : Yojson.Safe.t) : snapshot =
      let find_member = member in
      let find_channel = channel in
      let find_guild = guild in
      let find_presence = presence in
      let find_user = user_by_id in
      let find_thread_member = thread_member in
      let find_scheduled_event = scheduled_event in
      let find_auto_moderation_rule = auto_moderation_rule in
      let find_integration = integration in
      let find_voice_state = voice_state in
      let find_entitlement = entitlement in
      let find_subscription = subscription in
      let find_soundboard_sound = soundboard_sound in
      let find_stage_instance = stage_instance in
      let open Yojson.Safe.Util in
      let empty =
        {
          guild = None;
          channel = None;
          member = None;
          presence = None;
          role = None;
          user = None;
          thread_member = None;
          thread_members = [];
          emojis = [];
          stickers = [];
          scheduled_event = None;
          auto_moderation_rule = None;
          integration = None;
          voice_state = None;
          entitlement = None;
          subscription = None;
          soundboard_sound = None;
          stage_instance = None;
        }
      in
      let with_guild guild_id =
        match guild_id with
        | Some guild_id -> { empty with guild = find_guild c guild_id }
        | None -> empty
      in
      match event with
      | Discord_private.P_event.Guild_create
      | Discord_private.P_event.Guild_update
      | Discord_private.P_event.Guild_delete ->
          with_guild (json |> member "id" |> to_string_option)
      | Discord_private.P_event.Guild_integrations_update
      | Discord_private.P_event.Guild_members_chunk ->
          with_guild (json |> member "guild_id" |> to_string_option)
      | Discord_private.P_event.Guild_role_update -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "role" |> member "id" |> to_string_option )
          with
          | Some guild_id, Some role_id ->
              { empty with role = role c ~guild_id ~role_id }
          | _ -> empty)
      | Discord_private.P_event.Guild_role_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "role_id" |> to_string_option )
          with
          | Some guild_id, Some role_id ->
              { empty with role = role c ~guild_id ~role_id }
          | _ -> empty)
      | Discord_private.P_event.Guild_member_update
      | Discord_private.P_event.Guild_member_remove -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "user" |> member "id" |> to_string_option )
          with
          | Some guild_id, Some user_id ->
              { empty with member = find_member c ~guild_id ~user_id }
          | _ -> empty)
      | Discord_private.P_event.Guild_emojis_update -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> (
              match guild c guild_id with
              | Some g -> { empty with guild = Some g; emojis = Guild.emojis g }
              | None -> empty)
          | None -> empty)
      | Discord_private.P_event.Guild_stickers_update -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> (
              match guild c guild_id with
              | Some g ->
                  { empty with guild = Some g; stickers = Guild.stickers g }
              | None -> empty)
          | None -> empty)
      | Discord_private.P_event.Channel_update
      | Discord_private.P_event.Channel_delete
      | Discord_private.P_event.Thread_update
      | Discord_private.P_event.Thread_delete -> (
          match json |> member "id" |> to_string_option with
          | Some channel_id ->
              { empty with channel = find_channel c channel_id }
          | None -> empty)
      | Discord_private.P_event.Channel_pins_update
      | Discord_private.P_event.Webhooks_update -> (
          match json |> member "channel_id" |> to_string_option with
          | Some channel_id ->
              { empty with channel = find_channel c channel_id }
          | None -> empty)
      | Discord_private.P_event.Thread_list_sync ->
          with_guild (json |> member "guild_id" |> to_string_option)
      | Discord_private.P_event.Thread_member_update -> (
          match
            ( json |> member "id" |> to_string_option,
              json |> member "user_id" |> to_string_option )
          with
          | Some thread_id, Some user_id ->
              {
                empty with
                thread_member = find_thread_member c ~thread_id ~user_id;
              }
          | _ -> empty)
      | Discord_private.P_event.Thread_members_update -> (
          match json |> member "id" |> to_string_option with
          | Some thread_id ->
              let thread_members =
                string_list (json |> member "removed_member_ids")
                |> List.filter_map (fun user_id ->
                    find_thread_member c ~thread_id ~user_id)
              in
              { empty with channel = find_channel c thread_id; thread_members }
          | None -> empty)
      | Discord_private.P_event.Presence_update -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "user" |> member "id" |> to_string_option )
          with
          | Some guild_id, Some user_id ->
              { empty with presence = find_presence c ~guild_id ~user_id }
          | _ -> empty)
      | Discord_private.P_event.Voice_state_update -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "user_id" |> to_string_option )
          with
          | Some guild_id, Some user_id ->
              { empty with voice_state = find_voice_state c ~guild_id ~user_id }
          | _ -> empty)
      | Discord_private.P_event.Entitlement_update -> (
          match json |> member "id" |> to_string_option with
          | Some id -> { empty with entitlement = find_entitlement c id }
          | None -> empty)
      | Discord_private.P_event.Subscription_update -> (
          match json |> member "id" |> to_string_option with
          | Some id -> { empty with subscription = find_subscription c id }
          | None -> empty)
      | Discord_private.P_event.Guild_soundboard_sound_update
      | Discord_private.P_event.Guild_soundboard_sound_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "sound_id" |> to_string_option )
          with
          | Some guild_id, Some sound_id ->
              {
                empty with
                soundboard_sound = find_soundboard_sound c ~guild_id ~sound_id;
              }
          | _ -> empty)
      | Discord_private.P_event.Guild_soundboard_sounds_update ->
          with_guild (json |> member "guild_id" |> to_string_option)
      | Discord_private.P_event.User_update -> (
          match json |> member "id" |> to_string_option with
          | Some user_id -> { empty with user = find_user c user_id }
          | None -> empty)
      | Discord_private.P_event.Guild_scheduled_event_update -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "id" |> to_string_option )
          with
          | Some guild_id, Some event_id ->
              {
                empty with
                scheduled_event = find_scheduled_event c ~guild_id ~event_id;
              }
          | _ -> empty)
      | Discord_private.P_event.Guild_scheduled_event_user_add
      | Discord_private.P_event.Guild_scheduled_event_user_remove -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "guild_scheduled_event_id" |> to_string_option,
              json |> member "user_id" |> to_string_option )
          with
          | Some guild_id, Some event_id, Some user_id ->
              {
                empty with
                scheduled_event = find_scheduled_event c ~guild_id ~event_id;
                user = find_user c user_id;
              }
          | _ -> empty)
      | Discord_private.P_event.Auto_moderation_rule_update
      | Discord_private.P_event.Auto_moderation_rule_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "id" |> to_string_option )
          with
          | Some guild_id, Some rule_id ->
              {
                empty with
                auto_moderation_rule =
                  find_auto_moderation_rule c ~guild_id ~rule_id;
              }
          | _ -> empty)
      | Discord_private.P_event.Integration_update
      | Discord_private.P_event.Integration_delete -> (
          let guild_id =
            match json |> member "guild_id" |> to_string_option with
            | Some guild_id -> Some guild_id
            | None -> (
                match Integration.of_yojson json with
                | Ok integration -> Integration.guild_id integration
                | Error _ -> None)
          in
          match (guild_id, json |> member "id" |> to_string_option) with
          | Some guild_id, Some integration_id ->
              {
                empty with
                integration = find_integration c ~guild_id ~integration_id;
              }
          | _ -> empty)
      | Discord_private.P_event.Guild_audit_log_entry_create -> (
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> { empty with guild = find_guild c guild_id }
          | None -> empty)
      | Discord_private.P_event.Stage_instance_update
      | Discord_private.P_event.Stage_instance_delete -> (
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "channel_id" |> to_string_option )
          with
          | Some guild_id, Some channel_id ->
              {
                empty with
                stage_instance = find_stage_instance c ~guild_id ~channel_id;
              }
          | _ -> empty)
      | _ -> empty

    type reaction_event = {
      channel_id : string;
      message_id : string;
      guild_id : string option;
      user_id : string;
      emoji : Emoji.t;
      burst : bool;
      type_ : int;
      burst_colors : string list;
    }

    let reaction_event_of_yojson (json : Yojson.Safe.t) :
        (reaction_event, string) result =
      let open Yojson.Safe.Util in
      try
        let emoji =
          match Emoji.of_yojson (json |> member "emoji") with
          | Ok emoji -> emoji
          | Error msg -> raise (Failure msg)
        in
        Ok
          {
            channel_id = json |> member "channel_id" |> to_string;
            message_id = json |> member "message_id" |> to_string;
            guild_id = json |> member "guild_id" |> to_string_option;
            user_id = json |> member "user_id" |> to_string;
            emoji;
            burst =
              json |> member "burst" |> to_bool_option
              |> Option.value ~default:false;
            type_ =
              json |> member "type" |> to_int_option |> Option.value ~default:0;
            burst_colors = string_list (json |> member "burst_colors");
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let cache_payload_member (c : t) (name : string) (guild_id : string option)
        (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      match json |> member "member" with
      | `Null -> ()
      | member_json -> (
          match Member.of_yojson member_json with
          | Ok member ->
              (match guild_id with
              | Some guild_id ->
                  put_member c guild_id (User.id (Member.user member)) member
              | None -> ());
              put_user c (Member.user member)
          | Error msg -> log_decode_error c name msg)

    let payload_user_partial (json : Yojson.Safe.t) : User.Partial.t option =
      let open Yojson.Safe.Util in
      let decode (json : Yojson.Safe.t) : User.Partial.t option =
        match User.Partial.of_yojson json with
        | Ok user -> Some user
        | Error _ -> None
      in
      match json |> member "member" |> member "user" with
      | `Assoc _ as user -> decode user
      | _ -> (
          match json |> member "user" with
          | `Assoc _ as user -> decode user
          | _ -> None)

    let log_handler_error (event : string) (exn : exn) : unit =
      prerr_endline ("handler error (" ^ event ^ "): " ^ Printexc.to_string exn)

    let run_handler (event : string) (f : unit -> unit) : unit =
      try f () with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn -> log_handler_error event exn

    let fork_handler ~sw (event : string) (f : unit -> unit) : unit =
      Eio.Fiber.fork ~sw (fun () -> run_handler event f)

    let run_handler_actions ~(event : string) (actions : (unit -> unit) list) :
        unit =
      List.iter (run_handler event) actions

    let fork_event_worker ~sw ~(event : string) (actions : (unit -> unit) list)
        : unit =
      match actions with
      | [] -> ()
      | _ ->
          fork_handler ~sw event (fun () -> run_handler_actions ~event actions)

    let actions_of_handlers (handlers : 'a list) (f : 'a -> unit) :
        (unit -> unit) list =
      List.rev_map (fun handler () -> f handler) handlers

    let handler_actions (handlers : 'a list Atomic.t) (f : 'a -> unit) :
        (unit -> unit) list =
      actions_of_handlers (Atomic.get handlers) f

    let dispatch_shard_event ~sw (c : t) (shard : Discord_private.P_shard.t)
        (event : Discord_private.P_shard.event) : unit =
      let shard_id = Discord_private.P_shard.id shard in
      let run_actions name actions =
        fork_event_worker ~sw ~event:name actions
      in
      match event with
      | Discord_private.P_shard.Shard_ready ->
          let payload : Event_payload.Shard_ready.t = { shard_id } in
          run_actions "SHARD_READY"
            (handler_actions c.shard_ready_handlers (fun f -> f c payload))
      | Discord_private.P_shard.Shard_resumed replayed_events ->
          let payload : Event_payload.Shard_resume.t =
            { shard_id; replayed_events }
          in
          run_actions "SHARD_RESUME"
            (handler_actions c.shard_resume_handlers (fun f -> f c payload))
      | Discord_private.P_shard.Shard_disconnected { code; reason } ->
          let payload : Event_payload.Shard_disconnect.t =
            { shard_id; code; reason }
          in
          run_actions "SHARD_DISCONNECT"
            (handler_actions c.shard_disconnect_handlers (fun f -> f c payload))
      | Discord_private.P_shard.Shard_error { message } ->
          let payload : Event_payload.Shard_error.t = { shard_id; message } in
          let log : Event_payload.Log.t =
            { source = Event_payload.Log.Shard shard_id; message }
          in
          run_actions "SHARD_ERROR"
            (handler_actions c.shard_error_handlers (fun f -> f c payload)
            @ handler_actions c.error_handlers (fun f -> f c log))
      | Discord_private.P_shard.Shard_reconnecting { delay } ->
          let payload : Event_payload.Shard_reconnecting.t =
            { shard_id; delay }
          in
          run_actions "SHARD_RECONNECTING"
            (handler_actions c.shard_reconnecting_handlers (fun f ->
                 f c payload))
      | Discord_private.P_shard.Shard_invalidated reason ->
          let payload : Event_payload.Invalidated.t = { reason } in
          run_actions "INVALIDATED"
            (handler_actions c.invalidated_handlers (fun f -> f c payload))
      | Discord_private.P_shard.Shard_debug message ->
          let payload : Event_payload.Log.t =
            { source = Event_payload.Log.Shard shard_id; message }
          in
          run_actions "DEBUG"
            (handler_actions c.debug_handlers (fun f -> f c payload))
      | Discord_private.P_shard.Shard_warn message ->
          let payload : Event_payload.Log.t =
            { source = Event_payload.Log.Shard shard_id; message }
          in
          run_actions "WARN"
            (handler_actions c.warn_handlers (fun f -> f c payload))

    let dispatch_message_update ~sw (c : t) (json : Yojson.Safe.t) : unit =
      match Message_update.of_yojson json with
      | Error msg -> log_decode_error c "MESSAGE_UPDATE" msg
      | Ok update ->
          let old =
            message c
              ~channel_id:(Message_update.channel_id update)
              ~message_id:(Message_update.id update)
          in
          cache_message_update c update;
          (match Message_update.author update with
          | Some author -> put_user c author
          | None -> ());
          fork_event_worker ~sw ~event:"MESSAGE_UPDATE"
            (handler_actions c.message_update_handlers (fun f -> f c old update))

    let dispatch_message_delete ~sw (c : t) (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      match
        ( json |> member "channel_id" |> to_string_option,
          json |> member "id" |> to_string_option )
      with
      | Some channel_id, Some id ->
          let guild_id = json |> member "guild_id" |> to_string_option in
          let cached_message = message c ~channel_id ~message_id:id in
          cache_message_delete c ~channel_id ~message_id:id;
          let payload : Event_payload.Message_delete.t =
            { id; channel_id; guild_id; message = cached_message }
          in
          fork_event_worker ~sw ~event:"MESSAGE_DELETE"
            (handler_actions c.message_delete_handlers (fun f -> f c payload))
      | _ -> ()

    let dispatch_message_delete_bulk ~sw (c : t) (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      match json |> member "channel_id" |> to_string_option with
      | Some channel_id ->
          let guild_id = json |> member "guild_id" |> to_string_option in
          let ids = string_list (json |> member "ids") in
          let messages =
            List.filter_map (fun id -> message c ~channel_id ~message_id:id) ids
          in
          let channel = channel c channel_id in
          cache_message_delete_bulk c ~channel_id ~ids;
          let payload : Event_payload.Message_delete_bulk.t =
            { ids; channel_id; guild_id; messages; channel }
          in
          fork_event_worker ~sw ~event:"MESSAGE_DELETE_BULK"
            (handler_actions c.message_delete_bulk_handlers (fun f ->
                 f c payload))
      | None -> ()

    let added_reaction (update : reaction_event) (previous : Reaction.t option)
        (is_me : bool) : Reaction.t =
      match previous with
      | Some reaction ->
          let details = Reaction.count_details reaction in
          let count_details =
            if update.burst then
              Reaction.Count_details.make
                ~burst:(Reaction.Count_details.burst details + 1)
                ~normal:(Reaction.Count_details.normal details)
            else
              Reaction.Count_details.make
                ~burst:(Reaction.Count_details.burst details)
                ~normal:(Reaction.Count_details.normal details + 1)
          in
          let burst_colors =
            if update.burst then
              List.fold_left
                (fun colors color ->
                  if List.mem color colors then colors else colors @ [ color ])
                (Reaction.burst_colors reaction)
                update.burst_colors
            else Reaction.burst_colors reaction
          in
          Reaction.make
            ~channel_id:(Reaction.channel_id reaction)
            ~message_id:update.message_id ~emoji:(Reaction.emoji reaction)
            ~count:(Reaction.count reaction + 1)
            ~me:(Reaction.me reaction || (is_me && not update.burst))
            ~count_details ~burst_colors
            ~me_burst:(Reaction.me_burst reaction || (is_me && update.burst))
      | None ->
          let count_details =
            Reaction.Count_details.make
              ~burst:(if update.burst then 1 else 0)
              ~normal:(if update.burst then 0 else 1)
          in
          Reaction.make ~channel_id:update.channel_id
            ~message_id:update.message_id ~emoji:update.emoji ~count:1
            ~me:(is_me && not update.burst)
            ~count_details ~burst_colors:update.burst_colors
            ~me_burst:(is_me && update.burst)

    let removed_reaction (update : reaction_event)
        (previous : Reaction.t option) (is_me : bool) : Reaction.t =
      match previous with
      | Some reaction ->
          let count = Reaction.count reaction in
          let details = Reaction.count_details reaction in
          let count_details =
            if update.burst then
              Reaction.Count_details.make
                ~burst:(max 0 (Reaction.Count_details.burst details - 1))
                ~normal:(Reaction.Count_details.normal details)
            else
              Reaction.Count_details.make
                ~burst:(Reaction.Count_details.burst details)
                ~normal:(max 0 (Reaction.Count_details.normal details - 1))
          in
          Reaction.make
            ~channel_id:(Reaction.channel_id reaction)
            ~message_id:update.message_id ~emoji:(Reaction.emoji reaction)
            ~count:(max 0 (count - 1))
            ~me:
              (if is_me && not update.burst then false else Reaction.me reaction)
            ~count_details
            ~burst_colors:(Reaction.burst_colors reaction)
            ~me_burst:
              (if is_me && update.burst then false
               else Reaction.me_burst reaction)
      | None ->
          Reaction.make ~channel_id:update.channel_id
            ~message_id:update.message_id ~emoji:update.emoji ~count:0 ~me:false
            ~count_details:(Reaction.Count_details.make ~burst:0 ~normal:0)
            ~burst_colors:update.burst_colors ~me_burst:false

    let dispatch_reaction ~sw (c : t) (event : Discord_private.P_event.t)
        (json : Yojson.Safe.t) : unit =
      let name = Discord_private.P_event.to_string event in
      match reaction_event_of_yojson json with
      | Error msg -> log_decode_error c name msg
      | Ok update ->
          cache_payload_member c name update.guild_id json;
          let emoji = Emoji.identifier update.emoji in
          let previous = reaction c ~message_id:update.message_id ~emoji in
          cache_event c event json;
          let current = reaction c ~message_id:update.message_id ~emoji in
          let is_me =
            match c.user with
            | Some user -> User.id user = update.user_id
            | None -> false
          in
          let reaction =
            match current with
            | Some reaction -> reaction
            | None -> (
                match event with
                | Discord_private.P_event.Message_reaction_add ->
                    added_reaction update previous is_me
                | _ -> removed_reaction update previous is_me)
          in
          let user = user_by_id c update.user_id in
          let payload : Event_payload.Message_reaction.t =
            {
              reaction;
              reaction_partial = Reaction.partial reaction;
              user_id = update.user_id;
              user;
              user_partial = payload_user_partial json;
              details = { burst = update.burst; type_ = update.type_ };
            }
          in
          let handlers =
            match event with
            | Discord_private.P_event.Message_reaction_add ->
                c.message_reaction_add_handlers
            | _ -> c.message_reaction_remove_handlers
          in
          fork_event_worker ~sw ~event:name
            (handler_actions handlers (fun f -> f c payload))

    let dispatch_reaction_remove_all ~sw (c : t) (json : Yojson.Safe.t) : unit =
      let open Yojson.Safe.Util in
      match
        ( json |> member "channel_id" |> to_string_option,
          json |> member "message_id" |> to_string_option )
      with
      | Some channel_id, Some message_id ->
          let guild_id = json |> member "guild_id" |> to_string_option in
          let cached_message = message c ~channel_id ~message_id in
          let reactions = reactions_for_message c message_id in
          cache_event c Discord_private.P_event.Message_reaction_remove_all json;
          let payload : Event_payload.Message_reaction_remove_all.t =
            {
              message_id;
              channel_id;
              guild_id;
              message = cached_message;
              reactions;
            }
          in
          fork_event_worker ~sw ~event:"MESSAGE_REACTION_REMOVE_ALL"
            (handler_actions c.message_reaction_remove_all_handlers (fun f ->
                 f c payload))
      | _ -> ()

    let dispatch_reaction_remove_emoji ~sw (c : t) (json : Yojson.Safe.t) : unit
        =
      let open Yojson.Safe.Util in
      let name = "MESSAGE_REACTION_REMOVE_EMOJI" in
      match Emoji.of_yojson (json |> member "emoji") with
      | Error msg -> log_decode_error c name msg
      | Ok emoji -> (
          match
            ( json |> member "channel_id" |> to_string_option,
              json |> member "message_id" |> to_string_option )
          with
          | Some channel_id, Some message_id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              let removed =
                reaction c ~message_id ~emoji:(Emoji.identifier emoji)
              in
              cache_event c
                Discord_private.P_event.Message_reaction_remove_emoji json;
              let payload : Event_payload.Message_reaction_remove_emoji.t =
                { message_id; channel_id; guild_id; emoji; reaction = removed }
              in
              fork_event_worker ~sw ~event:name
                (handler_actions c.message_reaction_remove_emoji_handlers
                   (fun f -> f c payload))
          | _ -> ())

    let add_handler (c : t) (event : Discord_private.P_event.t)
        (f : t -> snapshot -> Yojson.Safe.t -> unit) : unit =
      let rec add () =
        let old = Atomic.get c.handlers in
        let tbl = Hashtbl.copy old in
        let existing =
          match Hashtbl.find_opt tbl event with Some l -> l | None -> []
        in
        Hashtbl.replace tbl event (f :: existing);
        if not (Atomic.compare_and_set c.handlers old tbl) then add ()
      in
      add ()

    let add_untyped_handler (c : t) (event : Discord_private.P_event.t)
        (f : t -> unit) : unit =
      add_handler c event (fun t _ _ -> f t)

    let add_decoded_handler (c : t) (event : Discord_private.P_event.t)
        (of_yojson : Yojson.Safe.t -> ('a, string) result) (f : t -> 'a -> unit)
        : unit =
      add_handler c event (fun t _ json ->
          match of_yojson json with
          | Ok payload -> f t payload
          | Error msg ->
              log_decode_error c (Discord_private.P_event.to_string event) msg)

    let add_message_handler (c : t) (f : t -> Message.t -> unit) : unit =
      let rec add () =
        let old = Atomic.get c.message_handlers in
        if not (Atomic.compare_and_set c.message_handlers old (f :: old)) then
          add ()
      in
      add ()

    let add_typed (r : 'a list Atomic.t) (f : 'a) : unit =
      let rec add () =
        let old = Atomic.get r in
        if not (Atomic.compare_and_set r old (f :: old)) then add ()
      in
      add ()

    let mark_unavailable (c : t) (guild_id : string) : bool =
      Eio.Mutex.use_rw ~protect:true c.unavailable_guilds_mutex (fun () ->
          if Hashtbl.mem c.unavailable_guilds guild_id then false
          else begin
            Hashtbl.replace c.unavailable_guilds guild_id ();
            true
          end)

    let mark_available (c : t) (guild_id : string) : bool =
      Eio.Mutex.use_rw ~protect:true c.unavailable_guilds_mutex (fun () ->
          let was_unavailable = Hashtbl.mem c.unavailable_guilds guild_id in
          Hashtbl.remove c.unavailable_guilds guild_id;
          was_unavailable)

    let diff ~(key : 'a -> string) ~(equal : 'a -> 'a -> bool) (old : 'a list)
        (current : 'a list) : 'a list * ('a * 'a) list * 'a list =
      let added =
        List.filter
          (fun new_item ->
            not (List.exists (fun old_item -> key old_item = key new_item) old))
          current
      in
      let updated =
        List.filter_map
          (fun new_item ->
            match
              List.find_opt (fun old_item -> key old_item = key new_item) old
            with
            | Some old_item when not (equal old_item new_item) ->
                Some (old_item, new_item)
            | _ -> None)
          current
      in
      let removed =
        List.filter
          (fun old_item ->
            not
              (List.exists
                 (fun new_item -> key new_item = key old_item)
                 current))
          old
      in
      (added, updated, removed)

    let diff_actions (handlers : 'a list Atomic.t) (items : 'b list)
        (f : 'a -> 'b -> unit) : (unit -> unit) list =
      List.concat
        (List.map
           (fun item ->
             handler_actions handlers (fun handler -> f handler item))
           items)

    let emoji_diff_actions (c : t) ~(old : Emoji.t list)
        ~(current : Emoji.t list) : (unit -> unit) list =
      let added, updated, removed =
        diff ~key:Emoji.identifier ~equal:Emoji.equal old current
      in
      diff_actions c.emoji_create_handlers added (fun f emoji -> f c emoji)
      @ diff_actions c.emoji_update_handlers updated (fun f (previous, emoji) ->
          f c previous emoji)
      @ diff_actions c.emoji_delete_handlers removed (fun f emoji -> f c emoji)

    let sticker_diff_actions (c : t) ~(old : Sticker.t list)
        ~(current : Sticker.t list) : (unit -> unit) list =
      let added, updated, removed =
        diff ~key:Sticker.id ~equal:Sticker.equal old current
      in
      diff_actions c.sticker_create_handlers added (fun f sticker ->
          f c sticker)
      @ diff_actions c.sticker_update_handlers updated
          (fun f (previous, sticker) -> f c previous sticker)
      @ diff_actions c.sticker_delete_handlers removed (fun f sticker ->
          f c sticker)

    let on_ready (c : t) (f : t -> unit) : unit =
      add_untyped_handler c Discord_private.P_event.Ready f

    let on_resumed (c : t) (f : t -> unit) : unit =
      add_untyped_handler c Discord_private.P_event.Resumed f

    let on_invalidated (c : t) (f : t -> Event_payload.Invalidated.t -> unit) :
        unit =
      add_typed c.invalidated_handlers f

    let on_debug (c : t) (f : t -> Event_payload.Log.t -> unit) : unit =
      add_typed c.debug_handlers f

    let on_warn (c : t) (f : t -> Event_payload.Log.t -> unit) : unit =
      add_typed c.warn_handlers f

    let on_error (c : t) (f : t -> Event_payload.Log.t -> unit) : unit =
      add_typed c.error_handlers f

    let on_shard_ready (c : t) (f : t -> Event_payload.Shard_ready.t -> unit) :
        unit =
      add_typed c.shard_ready_handlers f

    let on_shard_resume (c : t) (f : t -> Event_payload.Shard_resume.t -> unit)
        : unit =
      add_typed c.shard_resume_handlers f

    let on_shard_disconnect (c : t)
        (f : t -> Event_payload.Shard_disconnect.t -> unit) : unit =
      add_typed c.shard_disconnect_handlers f

    let on_shard_error (c : t) (f : t -> Event_payload.Shard_error.t -> unit) :
        unit =
      add_typed c.shard_error_handlers f

    let on_shard_reconnecting (c : t)
        (f : t -> Event_payload.Shard_reconnecting.t -> unit) : unit =
      add_typed c.shard_reconnecting_handlers f

    let on_application_command_permissions_update (c : t)
        (f :
          t -> Event_payload.Application_command_permissions_update.t -> unit) :
        unit =
      add_handler c
        Discord_private.P_event.Application_command_permissions_update
        (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "id" |> to_string_option,
              json |> member "application_id" |> to_string_option,
              json |> member "guild_id" |> to_string_option )
          with
          | Some id, Some application_id, Some guild_id ->
              let permissions =
                match json |> member "permissions" with
                | `List l ->
                    List.filter_map
                      (fun p ->
                        match p |> member "id" |> to_string_option with
                        | Some permission_id ->
                            Some
                              ({
                                 id = permission_id;
                                 type_ =
                                   p |> member "type" |> to_int_option
                                   |> Option.value ~default:0;
                                 permission =
                                   p |> member "permission" |> to_bool_option
                                   |> Option.value ~default:false;
                               }
                                : Event_payload
                                  .Application_command_permissions_update
                                  .permission)
                        | None -> None)
                      l
                | _ -> []
              in
              f t { id; application_id; guild_id; permissions }
          | _ ->
              log_decode_error c "APPLICATION_COMMAND_PERMISSIONS_UPDATE"
                "missing ids")

    let on_auto_moderation_rule_create (c : t)
        (f : t -> Auto_moderation.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Auto_moderation_rule_create
        Auto_moderation.of_yojson f

    let on_auto_moderation_rule_update (c : t)
        (f : t -> Auto_moderation.t option -> Auto_moderation.t -> unit) : unit
        =
      add_handler c Discord_private.P_event.Auto_moderation_rule_update
        (fun t snap json ->
          match Auto_moderation.of_yojson json with
          | Ok rule -> f t snap.auto_moderation_rule rule
          | Error msg -> log_decode_error c "AUTO_MODERATION_RULE_UPDATE" msg)

    let on_auto_moderation_rule_delete (c : t)
        (f : t -> Event_payload.Auto_moderation_rule_delete.t -> unit) : unit =
      add_handler c Discord_private.P_event.Auto_moderation_rule_delete
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "id" |> to_string_option )
          with
          | Some guild_id, Some rule_id ->
              f t { guild_id; rule_id; rule = snap.auto_moderation_rule }
          | _ -> log_decode_error c "AUTO_MODERATION_RULE_DELETE" "missing ids")

    let on_auto_moderation_action_execution (c : t)
        (f : t -> Event_payload.Auto_moderation_action_execution.t -> unit) :
        unit =
      add_handler c Discord_private.P_event.Auto_moderation_action_execution
        (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "rule_id" |> to_string_option,
              json |> member "user_id" |> to_string_option,
              Auto_moderation.action_of_yojson (json |> member "action") )
          with
          | Some guild_id, Some rule_id, Some user_id, Ok action ->
              let rule_trigger_type =
                json |> member "rule_trigger_type" |> to_int_option
                |> Option.value ~default:0
              in
              f t
                {
                  guild_id;
                  rule_id;
                  rule_trigger_type;
                  user_id;
                  action;
                  channel_id = json |> member "channel_id" |> to_string_option;
                  message_id = json |> member "message_id" |> to_string_option;
                  alert_system_message_id =
                    json |> member "alert_system_message_id" |> to_string_option;
                  content = json |> member "content" |> to_string_option;
                  matched_keyword =
                    json |> member "matched_keyword" |> to_string_option;
                  matched_content =
                    json |> member "matched_content" |> to_string_option;
                }
          | _, _, _, Error msg ->
              log_decode_error c "AUTO_MODERATION_ACTION_EXECUTION" msg
          | _ ->
              log_decode_error c "AUTO_MODERATION_ACTION_EXECUTION"
                "missing ids")

    let on_channel_create (c : t) (f : t -> Channel.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Channel_create
        Channel.of_yojson f

    let on_channel_update (c : t)
        (f : t -> Channel.t option -> Channel.t -> unit) : unit =
      add_handler c Discord_private.P_event.Channel_update (fun t snap json ->
          match Channel.of_yojson json with
          | Ok channel -> f t snap.channel channel
          | Error msg -> log_decode_error c "CHANNEL_UPDATE" msg)

    let on_channel_delete (c : t)
        (f : t -> Event_payload.Channel_delete.t -> unit) : unit =
      add_handler c Discord_private.P_event.Channel_delete (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "id" |> to_string_option with
          | Some id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              let type_ = json |> member "type" |> to_int_option in
              f t { id; guild_id; type_; channel = snap.channel }
          | None -> log_decode_error c "CHANNEL_DELETE" "missing id")

    let on_channel_pins_update (c : t)
        (f : t -> Event_payload.Channel_pins_update.t -> unit) : unit =
      add_handler c Discord_private.P_event.Channel_pins_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "channel_id" |> to_string_option with
          | Some channel_id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              let last_pin_timestamp =
                json |> member "last_pin_timestamp" |> to_string_option
              in
              f t
                {
                  channel_id;
                  guild_id;
                  last_pin_timestamp;
                  channel = snap.channel;
                }
          | None ->
              log_decode_error c "CHANNEL_PINS_UPDATE" "missing channel_id")

    let on_thread_create (c : t) (f : t -> Channel.t -> bool -> unit) : unit =
      add_handler c Discord_private.P_event.Thread_create (fun t _ json ->
          match Channel.of_yojson json with
          | Ok channel ->
              let open Yojson.Safe.Util in
              let newly_created =
                json |> member "newly_created" |> to_bool_option
                |> Option.value ~default:false
              in
              f t channel newly_created
          | Error msg -> log_decode_error c "THREAD_CREATE" msg)

    let on_thread_update (c : t)
        (f : t -> Channel.t option -> Channel.t -> unit) : unit =
      add_handler c Discord_private.P_event.Thread_update (fun t snap json ->
          match Channel.of_yojson json with
          | Ok channel -> f t snap.channel channel
          | Error msg -> log_decode_error c "THREAD_UPDATE" msg)

    let on_thread_delete (c : t)
        (f : t -> Event_payload.Channel_delete.t -> unit) : unit =
      add_handler c Discord_private.P_event.Thread_delete (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "id" |> to_string_option with
          | Some id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              let type_ = json |> member "type" |> to_int_option in
              f t { id; guild_id; type_; channel = snap.channel }
          | None -> log_decode_error c "THREAD_DELETE" "missing id")

    let on_thread_list_sync (c : t)
        (f : t -> Event_payload.Thread_list_sync.t -> unit) : unit =
      add_handler c Discord_private.P_event.Thread_list_sync (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id ->
              let channel_ids = string_list (json |> member "channel_ids") in
              let threads =
                decode_list c "THREAD_LIST_SYNC" Channel.of_yojson json
                  "threads"
              in
              let members =
                decode_list c "THREAD_LIST_SYNC" Thread_member.of_yojson json
                  "members"
              in
              f t
                { guild_id; channel_ids; threads; members; guild = snap.guild }
          | None -> log_decode_error c "THREAD_LIST_SYNC" "missing guild_id")

    let on_thread_member_update (c : t)
        (f : t -> Thread_member.t option -> Thread_member.t -> unit) : unit =
      add_handler c Discord_private.P_event.Thread_member_update
        (fun t snap json ->
          match Thread_member.of_yojson json with
          | Ok thread_member -> f t snap.thread_member thread_member
          | Error msg -> log_decode_error c "THREAD_MEMBER_UPDATE" msg)

    let on_thread_members_update (c : t)
        (f : t -> Event_payload.Thread_members_update.t -> unit) : unit =
      add_handler c Discord_private.P_event.Thread_members_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "id" |> to_string_option with
          | Some thread_id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              let added =
                decode_list c "THREAD_MEMBERS_UPDATE" Thread_member.of_yojson
                  json "added_members"
              in
              let removed_user_ids =
                string_list (json |> member "removed_member_ids")
              in
              let removed_partial =
                List.map
                  (fun (user_id : string) : Thread_member.Partial.t ->
                    {
                      id = None;
                      user_id = Some user_id;
                      join_timestamp = None;
                      flags = None;
                    })
                  removed_user_ids
              in
              let member_count =
                json |> member "member_count" |> to_int_option
                |> Option.value ~default:0
              in
              f t
                {
                  thread_id;
                  guild_id;
                  added;
                  removed = snap.thread_members;
                  removed_user_ids;
                  removed_partial;
                  member_count;
                  thread = snap.channel;
                }
          | None -> log_decode_error c "THREAD_MEMBERS_UPDATE" "missing id")

    let on_voice_channel_status_update (c : t)
        (f : t -> Event_payload.Voice_channel_status_update.t -> unit) : unit =
      add_handler c Discord_private.P_event.Voice_channel_status_update
        (fun t _ json ->
          let open Yojson.Safe.Util in
          match json |> member "id" |> to_string_option with
          | Some id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              let status = json |> member "status" |> to_string_option in
              f t { id; guild_id; status }
          | None ->
              log_decode_error c "VOICE_CHANNEL_STATUS_UPDATE" "missing id")

    let on_voice_channel_start_time_update (c : t)
        (f : t -> Event_payload.Voice_channel_start_time_update.t -> unit) :
        unit =
      add_handler c Discord_private.P_event.Voice_channel_start_time_update
        (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "id" |> to_string_option,
              json |> member "guild_id" |> to_string_option )
          with
          | Some id, Some guild_id ->
              let voice_start_time =
                json |> member "voice_start_time" |> to_string_option
              in
              f t { id; guild_id; voice_start_time }
          | _ ->
              log_decode_error c "VOICE_CHANNEL_START_TIME_UPDATE"
                "missing id or guild_id")

    let on_entitlement_create (c : t) (f : t -> Entitlement.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Entitlement_create
        Entitlement.of_yojson f

    let on_entitlement_update (c : t)
        (f : t -> Entitlement.t option -> Entitlement.t -> unit) : unit =
      add_handler c Discord_private.P_event.Entitlement_update
        (fun t snap json ->
          match Entitlement.of_yojson json with
          | Ok entitlement -> f t snap.entitlement entitlement
          | Error msg -> log_decode_error c "ENTITLEMENT_UPDATE" msg)

    let on_entitlement_delete (c : t) (f : t -> Entitlement.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Entitlement_delete
        Entitlement.of_yojson f

    let on_subscription_create (c : t) (f : t -> Subscription.t -> unit) : unit
        =
      add_decoded_handler c Discord_private.P_event.Subscription_create
        Subscription.of_yojson f

    let on_subscription_update (c : t)
        (f : t -> Subscription.t option -> Subscription.t -> unit) : unit =
      add_handler c Discord_private.P_event.Subscription_update
        (fun t snap json ->
          match Subscription.of_yojson json with
          | Ok subscription -> f t snap.subscription subscription
          | Error msg -> log_decode_error c "SUBSCRIPTION_UPDATE" msg)

    let on_subscription_delete (c : t) (f : t -> Subscription.t -> unit) : unit
        =
      add_decoded_handler c Discord_private.P_event.Subscription_delete
        Subscription.of_yojson f

    let on_guild_create (c : t) (f : t -> Guild.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Guild_create Guild.of_yojson
        f

    let on_guild_update (c : t) (f : t -> Guild.t option -> Guild.t -> unit) :
        unit =
      add_handler c Discord_private.P_event.Guild_update (fun t snap json ->
          match snap.guild with
          | Some cached -> (
              match Guild.merge cached json with
              | Ok guild -> f t snap.guild guild
              | Error msg -> log_decode_error c "GUILD_UPDATE" msg)
          | None -> (
              match Guild.of_yojson json with
              | Ok guild -> f t snap.guild guild
              | Error msg -> log_decode_error c "GUILD_UPDATE" msg))

    let on_guild_delete (c : t) (f : t -> Event_payload.Guild_delete.t -> unit)
        : unit =
      add_handler c Discord_private.P_event.Guild_delete (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "id" |> to_string_option with
          | Some id ->
              let unavailable =
                json |> member "unavailable" |> to_bool_option
                |> Option.value ~default:false
              in
              if not unavailable then
                f t { id; unavailable; guild = snap.guild }
          | None -> ())

    let on_guild_audit_log_entry_create (c : t)
        (f : t -> Event_payload.Guild_audit_log_entry.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_audit_log_entry_create
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              Audit_log.entry_of_yojson json )
          with
          | Some guild_id, Ok entry ->
              f t { guild_id; entry; guild = snap.guild }
          | Some _, Error msg ->
              log_decode_error c "GUILD_AUDIT_LOG_ENTRY_CREATE" msg
          | None, _ ->
              log_decode_error c "GUILD_AUDIT_LOG_ENTRY_CREATE"
                "missing guild_id")

    let on_guild_available (c : t) (f : t -> Guild.t -> unit) : unit =
      add_typed c.guild_available_handlers f

    let on_guild_unavailable (c : t)
        (f : t -> Event_payload.Guild_unavailable.t -> unit) : unit =
      add_typed c.guild_unavailable_handlers f

    let on_guild_ban_add (c : t) (f : t -> string -> Guild_ban.t -> unit) : unit
        =
      add_handler c Discord_private.P_event.Guild_ban_add (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              Guild_ban.of_yojson json )
          with
          | Some guild_id, Ok ban -> f t guild_id ban
          | Some _, Error msg -> log_decode_error c "GUILD_BAN_ADD" msg
          | None, _ -> ())

    let on_guild_ban_remove (c : t) (f : t -> string -> Guild_ban.t -> unit) :
        unit =
      add_handler c Discord_private.P_event.Guild_ban_remove (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              Guild_ban.of_yojson json )
          with
          | Some guild_id, Ok ban -> f t guild_id ban
          | Some _, Error msg -> log_decode_error c "GUILD_BAN_REMOVE" msg
          | None, _ -> ())

    let on_guild_emojis_update (c : t)
        (f : t -> string -> Emoji.t list -> Emoji.t list -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_emojis_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id ->
              let emojis =
                decode_list c "GUILD_EMOJIS_UPDATE" Emoji.of_yojson json
                  "emojis"
              in
              f t guild_id snap.emojis emojis
          | None -> ())

    let on_guild_stickers_update (c : t)
        (f : t -> string -> Sticker.t list -> Sticker.t list -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_stickers_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id ->
              let stickers =
                decode_list c "GUILD_STICKERS_UPDATE" Sticker.of_yojson json
                  "stickers"
              in
              f t guild_id snap.stickers stickers
          | None -> ())

    let on_emoji_create (c : t) (f : t -> Emoji.t -> unit) : unit =
      add_typed c.emoji_create_handlers f

    let on_emoji_update (c : t) (f : t -> Emoji.t -> Emoji.t -> unit) : unit =
      add_typed c.emoji_update_handlers f

    let on_emoji_delete (c : t) (f : t -> Emoji.t -> unit) : unit =
      add_typed c.emoji_delete_handlers f

    let on_sticker_create (c : t) (f : t -> Sticker.t -> unit) : unit =
      add_typed c.sticker_create_handlers f

    let on_sticker_update (c : t) (f : t -> Sticker.t -> Sticker.t -> unit) :
        unit =
      add_typed c.sticker_update_handlers f

    let on_sticker_delete (c : t) (f : t -> Sticker.t -> unit) : unit =
      add_typed c.sticker_delete_handlers f

    let on_guild_integrations_update (c : t)
        (f : t -> string -> Guild.t option -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_integrations_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id -> f t guild_id snap.guild
          | None -> ())

    let on_guild_member_add (c : t) (f : t -> string -> Member.t -> unit) : unit
        =
      add_handler c Discord_private.P_event.Guild_member_add (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              Member.of_yojson json )
          with
          | Some guild_id, Ok member -> f t guild_id member
          | Some _, Error msg -> log_decode_error c "GUILD_MEMBER_ADD" msg
          | None, _ -> ())

    let on_guild_member_available (c : t)
        (f : t -> Event_payload.Guild_member_available.t -> unit) : unit =
      add_typed c.guild_member_available_handlers f

    let on_guild_member_remove (c : t)
        (f : t -> Event_payload.Member_remove.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_member_remove
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              User.of_yojson (json |> member "user") )
          with
          | Some guild_id, Ok user ->
              f t { guild_id; user; member = snap.member }
          | Some _, Error msg -> log_decode_error c "GUILD_MEMBER_REMOVE" msg
          | None, _ -> ())

    let on_guild_member_update (c : t)
        (f : t -> string -> Member.t option -> Member.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_member_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              Member.of_yojson json )
          with
          | Some guild_id, Ok member -> f t guild_id snap.member member
          | Some _, Error msg -> log_decode_error c "GUILD_MEMBER_UPDATE" msg
          | None, _ -> ())

    let on_guild_members_chunk (c : t)
        (f : t -> Event_payload.Guild_members_chunk.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_members_chunk
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "guild_id" |> to_string_option with
          | None -> log_decode_error c "GUILD_MEMBERS_CHUNK" "missing guild_id"
          | Some guild_id ->
              let members =
                decode_list c "GUILD_MEMBERS_CHUNK" Member.of_yojson json
                  "members"
              in
              let presences =
                decode_list c "GUILD_MEMBERS_CHUNK" Presence.of_yojson json
                  "presences"
              in
              let count =
                json |> member "chunk_count" |> to_int_option
                |> Option.value ~default:0
              in
              let index =
                json |> member "chunk_index" |> to_int_option
                |> Option.value ~default:0
              in
              let nonce = json |> member "nonce" |> to_string_option in
              let not_found = string_list (json |> member "not_found") in
              f t
                {
                  guild_id;
                  members;
                  presences;
                  guild = snap.guild;
                  count;
                  index;
                  nonce;
                  not_found;
                })

    let role_of_json (json : Yojson.Safe.t) : (Role.t, string) result =
      let open Yojson.Safe.Util in
      Role.of_yojson (json |> member "role")

    let on_guild_role_create (c : t) (f : t -> string -> Role.t -> unit) : unit
        =
      add_handler c Discord_private.P_event.Guild_role_create (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            (json |> member "guild_id" |> to_string_option, role_of_json json)
          with
          | Some guild_id, Ok role -> f t guild_id role
          | Some _, Error msg -> log_decode_error c "GUILD_ROLE_CREATE" msg
          | None, _ -> ())

    let on_guild_role_update (c : t)
        (f : t -> string -> Role.t option -> Role.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_role_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            (json |> member "guild_id" |> to_string_option, role_of_json json)
          with
          | Some guild_id, Ok role -> f t guild_id snap.role role
          | Some _, Error msg -> log_decode_error c "GUILD_ROLE_UPDATE" msg
          | None, _ -> ())

    let on_guild_role_delete (c : t)
        (f : t -> Event_payload.Role_delete.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_role_delete
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "role_id" |> to_string_option )
          with
          | Some guild_id, Some role_id ->
              f t { guild_id; role_id; role = snap.role }
          | _ -> ())

    let on_guild_scheduled_event_create (c : t)
        (f : t -> Guild_scheduled_event.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Guild_scheduled_event_create
        Guild_scheduled_event.of_yojson f

    let on_guild_scheduled_event_update (c : t)
        (f :
          t -> Guild_scheduled_event.t option -> Guild_scheduled_event.t -> unit)
        : unit =
      add_handler c Discord_private.P_event.Guild_scheduled_event_update
        (fun t snap json ->
          match Guild_scheduled_event.of_yojson json with
          | Ok event -> f t snap.scheduled_event event
          | Error msg -> log_decode_error c "GUILD_SCHEDULED_EVENT_UPDATE" msg)

    let on_guild_scheduled_event_delete (c : t)
        (f : t -> Guild_scheduled_event.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Guild_scheduled_event_delete
        Guild_scheduled_event.of_yojson f

    let scheduled_event_user_payload (snap : snapshot) (json : Yojson.Safe.t) :
        Event_payload.Guild_scheduled_event_user.t option =
      let open Yojson.Safe.Util in
      match
        ( json |> member "guild_id" |> to_string_option,
          json |> member "guild_scheduled_event_id" |> to_string_option,
          json |> member "user_id" |> to_string_option )
      with
      | Some guild_id, Some event_id, Some user_id ->
          Some
            {
              guild_id;
              event_id;
              user_id;
              event = snap.scheduled_event;
              user = snap.user;
            }
      | _ -> None

    let on_guild_scheduled_event_user_add (c : t)
        (f : t -> Event_payload.Guild_scheduled_event_user.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_scheduled_event_user_add
        (fun t snap json ->
          match scheduled_event_user_payload snap json with
          | Some payload -> f t payload
          | None ->
              log_decode_error c "GUILD_SCHEDULED_EVENT_USER_ADD" "missing ids")

    let on_guild_scheduled_event_user_remove (c : t)
        (f : t -> Event_payload.Guild_scheduled_event_user.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_scheduled_event_user_remove
        (fun t snap json ->
          match scheduled_event_user_payload snap json with
          | Some payload -> f t payload
          | None ->
              log_decode_error c "GUILD_SCHEDULED_EVENT_USER_REMOVE"
                "missing ids")

    let on_guild_soundboard_sound_create (c : t)
        (f : t -> Soundboard_sound.t -> unit) : unit =
      add_decoded_handler c
        Discord_private.P_event.Guild_soundboard_sound_create
        Soundboard_sound.of_yojson f

    let on_guild_soundboard_sound_update (c : t)
        (f : t -> Soundboard_sound.t option -> Soundboard_sound.t -> unit) :
        unit =
      add_handler c Discord_private.P_event.Guild_soundboard_sound_update
        (fun t snap json ->
          match Soundboard_sound.of_yojson json with
          | Ok sound -> f t snap.soundboard_sound sound
          | Error msg -> log_decode_error c "GUILD_SOUNDBOARD_SOUND_UPDATE" msg)

    let on_guild_soundboard_sound_delete (c : t)
        (f : t -> Soundboard_sound.t -> unit) : unit =
      add_handler c Discord_private.P_event.Guild_soundboard_sound_delete
        (fun t snap json ->
          match snap.soundboard_sound with
          | Some sound -> f t sound
          | None -> (
              match Soundboard_sound.of_yojson json with
              | Ok sound -> f t sound
              | Error msg ->
                  log_decode_error c "GUILD_SOUNDBOARD_SOUND_DELETE" msg))

    let on_guild_soundboard_sound_delete_partial (c : t)
        (f : t -> Event_payload.Guild_soundboard_sound_delete.t -> unit) : unit
        =
      add_handler c Discord_private.P_event.Guild_soundboard_sound_delete
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "sound_id" |> to_string_option )
          with
          | Some guild_id, Some sound_id ->
              let sound =
                match snap.soundboard_sound with
                | Some sound -> Some (Soundboard_sound.partial sound)
                | None -> (
                    match Soundboard_sound.Partial.of_yojson json with
                    | Ok sound -> Some sound
                    | Error msg ->
                        log_decode_error c "GUILD_SOUNDBOARD_SOUND_DELETE" msg;
                        None)
              in
              f t { guild_id; sound_id; sound }
          | _ ->
              log_decode_error c "GUILD_SOUNDBOARD_SOUND_DELETE" "missing ids")

    let on_guild_soundboard_sounds_update (c : t)
        (f : t -> Event_payload.Guild_soundboard_sounds_update.t -> unit) : unit
        =
      add_handler c Discord_private.P_event.Guild_soundboard_sounds_update
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "guild_id" |> to_string_option with
          | Some guild_id ->
              let sounds =
                decode_list c "GUILD_SOUNDBOARD_SOUNDS_UPDATE"
                  Soundboard_sound.of_yojson json "soundboard_sounds"
              in
              f t { guild_id; sounds; guild = snap.guild }
          | None ->
              log_decode_error c "GUILD_SOUNDBOARD_SOUNDS_UPDATE"
                "missing guild_id")

    let on_integration_create (c : t) (f : t -> Integration.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Integration_create
        Integration.of_yojson f

    let on_integration_update (c : t)
        (f : t -> Integration.t option -> Integration.t -> unit) : unit =
      add_handler c Discord_private.P_event.Integration_update
        (fun t snap json ->
          match Integration.of_yojson json with
          | Ok integration -> f t snap.integration integration
          | Error msg -> log_decode_error c "INTEGRATION_UPDATE" msg)

    let on_integration_delete (c : t)
        (f : t -> Event_payload.Integration_delete.t -> unit) : unit =
      add_handler c Discord_private.P_event.Integration_delete
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "id" |> to_string_option,
              json |> member "guild_id" |> to_string_option )
          with
          | Some id, Some guild_id ->
              let application_id =
                json |> member "application_id" |> to_string_option
              in
              f t
                { id; guild_id; application_id; integration = snap.integration }
          | _ -> log_decode_error c "INTEGRATION_DELETE" "missing ids")

    let add_collector (c : t) (collector : collector) : unit =
      let rec add () =
        let old = Atomic.get c.collectors in
        if not (Atomic.compare_and_set c.collectors old (collector :: old)) then
          add ()
      in
      add ()

    let remove_collector (c : t) (collector : collector) : unit =
      let rec remove () =
        let old = Atomic.get c.collectors in
        let remaining =
          List.filter (fun existing -> existing != collector) old
        in
        if List.length remaining = List.length old then ()
        else if not (Atomic.compare_and_set c.collectors old remaining) then
          remove ()
      in
      remove ()

    let resolve_collectors (c : t) (interaction : Interaction.t) : unit =
      let rec take () =
        let old = Atomic.get c.collectors in
        let matching, remaining =
          List.partition (fun collector -> collector.matches interaction) old
        in
        match matching with
        | [] -> []
        | _ ->
            if Atomic.compare_and_set c.collectors old remaining then matching
            else take ()
      in
      List.iter
        (fun collector ->
          Eio.Promise.resolve collector.resolver (Some interaction))
        (take ())

    let add_routed_handler (table : ('key, 'handler list) Hashtbl.t Atomic.t)
        (key : 'key) (handler : 'handler) : unit =
      let rec add () =
        let old = Atomic.get table in
        let tbl = Hashtbl.copy old in
        let existing =
          match Hashtbl.find_opt tbl key with
          | Some handlers -> handlers
          | None -> []
        in
        Hashtbl.replace tbl key (handler :: existing);
        if not (Atomic.compare_and_set table old tbl) then add ()
      in
      add ()

    let routed_handler_actions
        (table : ('key, 'handler list) Hashtbl.t Atomic.t) (key : 'key)
        (f : 'handler -> unit) : (unit -> unit) list =
      match Hashtbl.find_opt (Atomic.get table) key with
      | Some handlers -> actions_of_handlers handlers f
      | None -> []

    let dispatch_interaction (c : t) (interaction : Interaction.t) : unit =
      let actions =
        handler_actions c.interaction_handlers (fun f -> f c interaction)
      in
      let routed_actions =
        match Interaction.data interaction with
        | Some (Interaction.Command_data data) ->
            routed_handler_actions c.command_handlers
              (Interaction.Command_data.name data) (fun f ->
                f c interaction data)
        | Some (Interaction.Autocomplete_data data) ->
            routed_handler_actions c.autocomplete_handlers
              (Interaction.Autocomplete_data.name data) (fun f ->
                f c interaction data)
        | Some (Interaction.Component_data data) ->
            routed_handler_actions c.component_handlers
              (Interaction.Component_data.custom_id data) (fun f ->
                f c interaction data)
        | Some (Interaction.Modal_data data) ->
            routed_handler_actions c.modal_handlers
              (Interaction.Modal_data.custom_id data) (fun f ->
                f c interaction data)
        | None -> []
      in
      run_handler "INTERACTION_CREATE" (fun () ->
          resolve_collectors c interaction);
      run_handler_actions ~event:"INTERACTION_CREATE" (actions @ routed_actions)

    let ensure_interaction_dispatch (c : t) : unit =
      let rec ensure () =
        if Atomic.get c.interaction_dispatch_installed then ()
        else if
          Atomic.compare_and_set c.interaction_dispatch_installed false true
        then
          add_decoded_handler c Discord_private.P_event.Interaction_create
            Interaction.of_yojson (fun t interaction ->
              dispatch_interaction t interaction)
        else ensure ()
      in
      ensure ()

    let on_interaction_create (c : t) (f : t -> Interaction.t -> unit) : unit =
      ensure_interaction_dispatch c;
      add_typed c.interaction_handlers f

    let on_command (c : t) (name : string)
        (f : t -> Interaction.t -> Interaction.Command_data.t -> unit) : unit =
      ensure_interaction_dispatch c;
      add_routed_handler c.command_handlers name f

    let on_autocomplete (c : t) (name : string)
        (f : t -> Interaction.t -> Interaction.Autocomplete_data.t -> unit) :
        unit =
      ensure_interaction_dispatch c;
      add_routed_handler c.autocomplete_handlers name f

    let on_component (c : t) (custom_id : string)
        (f : t -> Interaction.t -> Interaction.Component_data.t -> unit) : unit
        =
      ensure_interaction_dispatch c;
      add_routed_handler c.component_handlers custom_id f

    let on_modal (c : t) (custom_id : string)
        (f : t -> Interaction.t -> Interaction.Modal_data.t -> unit) : unit =
      ensure_interaction_dispatch c;
      add_routed_handler c.modal_handlers custom_id f

    let collect (c : t) ~(clock : 'a Eio.Time.clock) ?timeout
        ~(matches : Interaction.t -> bool) () : Interaction.t option =
      ensure_interaction_dispatch c;
      let promise, resolver = Eio.Promise.create () in
      let collector = { matches; promise; resolver } in
      add_collector c collector;
      Fun.protect
        ~finally:(fun () -> remove_collector c collector)
        (fun () ->
          match timeout with
          | None -> Eio.Promise.await promise
          | Some seconds -> (
              match
                Eio.Time.with_timeout clock seconds (fun () ->
                    Ok (Eio.Promise.await promise))
              with
              | Ok result -> result
              | Error `Timeout -> None))

    let collect_component (c : t) ~(clock : 'a Eio.Time.clock) ?timeout
        (matches : Interaction.t -> Interaction.Component_data.t -> bool) :
        Interaction.t option =
      collect c ~clock ?timeout
        ~matches:(fun interaction ->
          match Interaction.data interaction with
          | Some (Interaction.Component_data data) -> matches interaction data
          | _ -> false)
        ()

    let collect_modal (c : t) ~(clock : 'a Eio.Time.clock) ?timeout
        (matches : Interaction.t -> Interaction.Modal_data.t -> bool) :
        Interaction.t option =
      collect c ~clock ?timeout
        ~matches:(fun interaction ->
          match Interaction.data interaction with
          | Some (Interaction.Modal_data data) -> matches interaction data
          | _ -> false)
        ()

    let on_invite_create (c : t)
        (f : t -> Event_payload.Invite_create.t -> unit) : unit =
      add_handler c Discord_private.P_event.Invite_create (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "code" |> to_string_option,
              json |> member "channel_id" |> to_string_option )
          with
          | Some code, Some channel_id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              let invite =
                match Invite.of_yojson json with
                | Ok invite -> Some invite
                | Error msg ->
                    log_decode_error c "INVITE_CREATE" msg;
                    None
              in
              f t { code; channel_id; guild_id; invite }
          | None, _ -> log_decode_error c "INVITE_CREATE" "missing code"
          | _, None -> log_decode_error c "INVITE_CREATE" "missing channel_id")

    let on_invite_delete (c : t)
        (f : t -> Event_payload.Invite_delete.t -> unit) : unit =
      add_handler c Discord_private.P_event.Invite_delete (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "code" |> to_string_option,
              json |> member "channel_id" |> to_string_option )
          with
          | Some code, Some channel_id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              f t { code; channel_id; guild_id }
          | None, _ -> log_decode_error c "INVITE_DELETE" "missing code"
          | _, None -> log_decode_error c "INVITE_DELETE" "missing channel_id")

    let on_message (c : t) (f : t -> Message.t -> unit) : unit =
      add_message_handler c f

    let on_message_update (c : t)
        (f : t -> Message.t option -> Message_update.t -> unit) : unit =
      add_typed c.message_update_handlers f

    let on_message_delete (c : t)
        (f : t -> Event_payload.Message_delete.t -> unit) : unit =
      add_typed c.message_delete_handlers f

    let on_message_delete_bulk (c : t)
        (f : t -> Event_payload.Message_delete_bulk.t -> unit) : unit =
      add_typed c.message_delete_bulk_handlers f

    let on_message_reaction_add (c : t)
        (f : t -> Event_payload.Message_reaction.t -> unit) : unit =
      add_typed c.message_reaction_add_handlers f

    let on_message_reaction_remove (c : t)
        (f : t -> Event_payload.Message_reaction.t -> unit) : unit =
      add_typed c.message_reaction_remove_handlers f

    let on_message_reaction_remove_all (c : t)
        (f : t -> Event_payload.Message_reaction_remove_all.t -> unit) : unit =
      add_typed c.message_reaction_remove_all_handlers f

    let on_message_reaction_remove_emoji (c : t)
        (f : t -> Event_payload.Message_reaction_remove_emoji.t -> unit) : unit
        =
      add_typed c.message_reaction_remove_emoji_handlers f

    let poll_vote_payload (c : t) (json : Yojson.Safe.t) :
        (Event_payload.Message_poll_vote.t, string) result =
      let open Yojson.Safe.Util in
      try
        let user_id = json |> member "user_id" |> to_string in
        let channel_id = json |> member "channel_id" |> to_string in
        let message_id = json |> member "message_id" |> to_string in
        let guild_id = json |> member "guild_id" |> to_string_option in
        let answer_id = json |> member "answer_id" |> to_int in
        let poll =
          match message c ~channel_id ~message_id with
          | Some message -> Message.poll message
          | None -> None
        in
        let answer : Poll.Answer.Partial.t =
          let fallback : Poll.Answer.Partial.t =
            { answer_id = Some answer_id; media = None }
          in
          match poll with
          | Some poll -> (
              match
                List.find_opt
                  (fun answer -> Poll.Answer.answer_id answer = answer_id)
                  (Poll.answers poll)
              with
              | Some answer -> Poll.Answer.partial answer
              | None -> fallback)
          | None -> fallback
        in
        Ok
          ({
             user_id;
             channel_id;
             message_id;
             guild_id;
             answer_id;
             answer;
             poll;
           }
            : Event_payload.Message_poll_vote.t)
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let on_message_poll_vote_add (c : t)
        (f : t -> Event_payload.Message_poll_vote.t -> unit) : unit =
      add_handler c Discord_private.P_event.Message_poll_vote_add
        (fun t _ json ->
          match poll_vote_payload t json with
          | Ok payload -> f t payload
          | Error msg -> log_decode_error c "MESSAGE_POLL_VOTE_ADD" msg)

    let on_message_poll_vote_remove (c : t)
        (f : t -> Event_payload.Message_poll_vote.t -> unit) : unit =
      add_handler c Discord_private.P_event.Message_poll_vote_remove
        (fun t _ json ->
          match poll_vote_payload t json with
          | Ok payload -> f t payload
          | Error msg -> log_decode_error c "MESSAGE_POLL_VOTE_REMOVE" msg)

    let on_presence_update (c : t)
        (f : t -> Presence.t option -> Presence.t -> unit) : unit =
      add_handler c Discord_private.P_event.Presence_update (fun t snap json ->
          match Presence.of_yojson json with
          | Ok presence -> f t snap.presence presence
          | Error msg -> log_decode_error c "PRESENCE_UPDATE" msg)

    let on_stage_instance_create (c : t) (f : t -> Stage_instance.t -> unit) :
        unit =
      add_handler c Discord_private.P_event.Stage_instance_create
        (fun t _ json ->
          match Stage_instance.of_yojson json with
          | Ok instance -> f t instance
          | Error msg -> log_decode_error c "STAGE_INSTANCE_CREATE" msg)

    let on_stage_instance_update (c : t)
        (f : t -> Stage_instance.t option -> Stage_instance.t -> unit) : unit =
      add_handler c Discord_private.P_event.Stage_instance_update
        (fun t snap json ->
          match Stage_instance.of_yojson json with
          | Ok instance -> f t snap.stage_instance instance
          | Error msg -> log_decode_error c "STAGE_INSTANCE_UPDATE" msg)

    let on_stage_instance_delete (c : t)
        (f : t -> Event_payload.Stage_instance_delete.t -> unit) : unit =
      add_handler c Discord_private.P_event.Stage_instance_delete
        (fun t snap json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "guild_id" |> to_string_option,
              json |> member "channel_id" |> to_string_option )
          with
          | Some guild_id, Some channel_id ->
              f t
                {
                  Event_payload.Stage_instance_delete.guild_id;
                  channel_id;
                  stage_instance = snap.stage_instance;
                }
          | _ ->
              log_decode_error c "STAGE_INSTANCE_DELETE"
                "missing guild_id or channel_id")

    let on_typing_start (c : t) (f : t -> Typing.t -> unit) : unit =
      add_decoded_handler c Discord_private.P_event.Typing_start
        Typing.of_yojson (fun t typing ->
          let typing =
            match (Typing.member typing, Typing.guild_id typing) with
            | None, Some guild_id -> (
                match member t ~guild_id ~user_id:(Typing.user_id typing) with
                | Some member -> { typing with member = Some member }
                | None -> typing)
            | _ -> typing
          in
          (match Typing.member typing with
          | Some member -> put_user t (Member.user member)
          | None -> ());
          f t typing)

    let on_user_update (c : t) (f : t -> User.t option -> User.t -> unit) : unit
        =
      add_handler c Discord_private.P_event.User_update (fun t snap json ->
          match User.of_yojson json with
          | Ok user -> f t snap.user user
          | Error msg -> log_decode_error c "USER_UPDATE" msg)

    let on_voice_channel_effect_send (c : t)
        (f : t -> Event_payload.Voice_channel_effect.t -> unit) : unit =
      add_handler c Discord_private.P_event.Voice_channel_effect_send
        (fun t _ json ->
          let open Yojson.Safe.Util in
          try
            let emoji =
              match json |> member "emoji" with
              | `Null -> None
              | emoji -> (
                  match Emoji.of_yojson emoji with
                  | Ok emoji -> Some emoji
                  | Error msg -> raise (Failure msg))
            in
            let payload : Event_payload.Voice_channel_effect.t =
              {
                channel_id = json |> member "channel_id" |> to_string;
                guild_id = json |> member "guild_id" |> to_string;
                user_id = json |> member "user_id" |> to_string;
                emoji;
                animation_id = json |> member "animation_id" |> to_int_option;
                animation_type =
                  json |> member "animation_type" |> to_int_option;
                sound_id = json |> member "sound_id" |> to_string_option;
                sound_volume = json |> member "sound_volume" |> to_float_option;
              }
            in
            f t payload
          with
          | Type_error (msg, _) ->
              log_decode_error c "VOICE_CHANNEL_EFFECT_SEND" msg
          | Undefined (msg, _) ->
              log_decode_error c "VOICE_CHANNEL_EFFECT_SEND" msg
          | Failure msg -> log_decode_error c "VOICE_CHANNEL_EFFECT_SEND" msg)

    let on_voice_state_update (c : t)
        (f : t -> Voice_state.t option -> Voice_state.t -> unit) : unit =
      add_handler c Discord_private.P_event.Voice_state_update
        (fun t snap json ->
          match Voice_state.of_yojson json with
          | Ok voice_state -> f t snap.voice_state voice_state
          | Error msg -> log_decode_error c "VOICE_STATE_UPDATE" msg)

    let on_voice_server_update (c : t)
        (f : t -> Event_payload.Voice_server_update.t -> unit) : unit =
      add_handler c Discord_private.P_event.Voice_server_update (fun t _ json ->
          let open Yojson.Safe.Util in
          match
            ( json |> member "token" |> to_string_option,
              json |> member "guild_id" |> to_string_option )
          with
          | Some token, Some guild_id ->
              let endpoint = json |> member "endpoint" |> to_string_option in
              f t { token; guild_id; endpoint }
          | _ ->
              log_decode_error c "VOICE_SERVER_UPDATE"
                "missing token or guild_id")

    let on_webhooks_update (c : t)
        (f : t -> Event_payload.Webhooks_update.t -> unit) : unit =
      add_handler c Discord_private.P_event.Webhooks_update (fun t snap json ->
          let open Yojson.Safe.Util in
          match json |> member "channel_id" |> to_string_option with
          | Some channel_id ->
              let guild_id = json |> member "guild_id" |> to_string_option in
              f t { guild_id; channel_id; channel = snap.channel }
          | None -> log_decode_error c "WEBHOOKS_UPDATE" "missing channel_id")

    let create (i : int) : t =
      {
        token = None;
        intents = i;
        cache_options = default_cache_options;
        guilds = Hashtbl.create 0;
        guilds_mutex = Eio.Mutex.create ();
        channels = Hashtbl.create 0;
        channels_mutex = Eio.Mutex.create ();
        members = Hashtbl.create 0;
        members_mutex = Eio.Mutex.create ();
        member_order = Queue.create ();
        presences = Hashtbl.create 0;
        presences_mutex = Eio.Mutex.create ();
        presence_order = Queue.create ();
        messages = Hashtbl.create 0;
        messages_mutex = Eio.Mutex.create ();
        message_order = Hashtbl.create 0;
        users = Hashtbl.create 0;
        users_mutex = Eio.Mutex.create ();
        roles = Hashtbl.create 0;
        roles_mutex = Eio.Mutex.create ();
        reactions = Hashtbl.create 0;
        reactions_mutex = Eio.Mutex.create ();
        reaction_order = Queue.create ();
        thread_members = Hashtbl.create 0;
        thread_members_mutex = Eio.Mutex.create ();
        thread_member_order = Queue.create ();
        scheduled_events = Hashtbl.create 0;
        scheduled_events_mutex = Eio.Mutex.create ();
        stage_instances = Hashtbl.create 0;
        stage_instances_mutex = Eio.Mutex.create ();
        auto_moderation_rules = Hashtbl.create 0;
        auto_moderation_rules_mutex = Eio.Mutex.create ();
        integrations = Hashtbl.create 0;
        integrations_mutex = Eio.Mutex.create ();
        unavailable_guilds = Hashtbl.create 0;
        unavailable_guilds_mutex = Eio.Mutex.create ();
        voice_states = Hashtbl.create 0;
        voice_states_mutex = Eio.Mutex.create ();
        voice_state_order = Queue.create ();
        voice_connections = Hashtbl.create 0;
        voice_connections_mutex = Eio.Mutex.create ();
        entitlements = Hashtbl.create 0;
        entitlements_mutex = Eio.Mutex.create ();
        subscriptions = Hashtbl.create 0;
        subscriptions_mutex = Eio.Mutex.create ();
        soundboard_sounds = Hashtbl.create 0;
        soundboard_sounds_mutex = Eio.Mutex.create ();
        decode_errors = Atomic.make [];
        shards = Hashtbl.create 0;
        shards_mutex = Eio.Mutex.create ();
        sw = None;
        env = None;
        num_shards = 0;
        ready_at = None;
        stopping = false;
        handlers = Atomic.make (Hashtbl.create 0);
        message_handlers = Atomic.make [];
        message_update_handlers = Atomic.make [];
        message_delete_handlers = Atomic.make [];
        message_delete_bulk_handlers = Atomic.make [];
        message_reaction_add_handlers = Atomic.make [];
        message_reaction_remove_handlers = Atomic.make [];
        message_reaction_remove_all_handlers = Atomic.make [];
        message_reaction_remove_emoji_handlers = Atomic.make [];
        emoji_create_handlers = Atomic.make [];
        emoji_update_handlers = Atomic.make [];
        emoji_delete_handlers = Atomic.make [];
        sticker_create_handlers = Atomic.make [];
        sticker_update_handlers = Atomic.make [];
        sticker_delete_handlers = Atomic.make [];
        guild_available_handlers = Atomic.make [];
        guild_unavailable_handlers = Atomic.make [];
        guild_member_available_handlers = Atomic.make [];
        invalidated_handlers = Atomic.make [];
        debug_handlers = Atomic.make [];
        warn_handlers = Atomic.make [];
        error_handlers = Atomic.make [];
        shard_ready_handlers = Atomic.make [];
        shard_resume_handlers = Atomic.make [];
        shard_disconnect_handlers = Atomic.make [];
        shard_error_handlers = Atomic.make [];
        shard_reconnecting_handlers = Atomic.make [];
        collectors = Atomic.make [];
        interaction_handlers = Atomic.make [];
        command_handlers = Atomic.make (Hashtbl.create 0);
        autocomplete_handlers = Atomic.make (Hashtbl.create 0);
        component_handlers = Atomic.make (Hashtbl.create 0);
        modal_handlers = Atomic.make (Hashtbl.create 0);
        interaction_dispatch_installed = Atomic.make false;
        user = None;
        application = None;
        application_fetch_started = Atomic.make false;
        rest = None;
      }

    let start_with_shards ?shard_ids ?num_shards ~(env : Eio_unix.Stdenv.base)
        (c : t) (token : string) : unit =
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      c.token <- Some token;
      c.stopping <- false;
      Fun.protect
        ~finally:(fun () ->
          c.sw <- None;
          c.env <- None)
        (fun () ->
          try
            Eio.Switch.run @@ fun sw ->
            c.sw <- Some sw;
            c.env <- Some env;

            let rest = Rest.create ~sw ~net ~clock ~token () in
            c.rest <- Some rest;
            let info = Rest.gateway_bot rest in
            let num_shards =
              match num_shards with Some value -> value | None -> info.shards
            in
            c.num_shards <- num_shards;
            let shard_ids =
              match shard_ids with
              | Some ids -> ids
              | None -> List.init num_shards Fun.id
            in
            List.iter
              (fun id ->
                if id < 0 || id >= num_shards then
                  invalid_arg
                    (Printf.sprintf "client: shard id %d is out of range" id))
              shard_ids;
            let session_limit_waited = ref false in
            let open Yojson.Safe.Util in
            let dispatch (name : string) (json : Yojson.Safe.t) : unit =
              match Discord_private.P_event.of_string name with
              | None -> ()
              | Some Discord_private.P_event.Message_create -> (
                  match Message.of_yojson json with
                  | Ok message ->
                      cache_message c message;
                      put_user c (Message.author message);
                      List.iter (put_user c) (Message.mentions message);
                      (match
                         (Message.member message, Message.guild_id message)
                       with
                      | Some member, Some guild_id ->
                          put_member c guild_id
                            (User.id (Member.user member))
                            member
                      | _ -> ());
                      update_channel_last_message_id c
                        (Message.channel_id message)
                        (Message.id message);
                      refresh_message_reactions c message;
                      fork_event_worker ~sw ~event:"MESSAGE_CREATE"
                        (handler_actions c.message_handlers (fun f ->
                             f c message))
                  | Error msg -> log_decode_error c "MESSAGE_CREATE" msg)
              | Some Discord_private.P_event.Message_update ->
                  dispatch_message_update ~sw c json
              | Some Discord_private.P_event.Message_delete ->
                  dispatch_message_delete ~sw c json
              | Some Discord_private.P_event.Message_delete_bulk ->
                  dispatch_message_delete_bulk ~sw c json
              | Some
                  (( Discord_private.P_event.Message_reaction_add
                   | Discord_private.P_event.Message_reaction_remove ) as event)
                ->
                  dispatch_reaction ~sw c event json
              | Some Discord_private.P_event.Message_reaction_remove_all ->
                  dispatch_reaction_remove_all ~sw c json
              | Some Discord_private.P_event.Message_reaction_remove_emoji ->
                  dispatch_reaction_remove_emoji ~sw c json
              | Some event ->
                  let available_members =
                    match event with
                    | Discord_private.P_event.Guild_members_chunk -> (
                        match json |> member "guild_id" |> to_string_option with
                        | Some guild_id -> (
                            match json |> member "members" with
                            | `List members ->
                                let decoded =
                                  List.filter_map
                                    (fun member_json ->
                                      match Member.of_yojson member_json with
                                      | Ok member -> Some member
                                      | Error msg ->
                                          log_decode_error c
                                            "GUILD_MEMBERS_CHUNK" msg;
                                          None)
                                    members
                                in
                                Eio.Mutex.use_ro c.members_mutex (fun () ->
                                    List.filter_map
                                      (fun member ->
                                        let user_id =
                                          User.id (Member.user member)
                                        in
                                        if
                                          Hashtbl.mem c.members
                                            (guild_id, user_id)
                                        then None
                                        else Some (guild_id, member))
                                      decoded)
                            | _ -> [])
                        | None -> [])
                    | _ -> []
                  in
                  let snap = snapshot_event c event json in
                  cache_event c event json;
                  route_voice_event c event json;
                  (match event with
                  | Discord_private.P_event.Ready ->
                      (match User.of_yojson (json |> member "user") with
                      | Ok user -> c.user <- Some user
                      | Error _ -> ());
                      if c.ready_at = None then
                        c.ready_at <- Some (Unix.gettimeofday ());
                      if
                        c.application = None
                        && Atomic.compare_and_set c.application_fetch_started
                             false true
                      then
                        Eio.Fiber.fork ~sw (fun () ->
                            Fun.protect
                              ~finally:(fun () ->
                                Atomic.set c.application_fetch_started false)
                              (fun () ->
                                try
                                  let application = Application.fetch rest in
                                  c.application <- Some application
                                with
                                | Eio.Cancel.Cancelled _ as exn -> raise exn
                                | exn ->
                                    emit_log c.warn_handlers c
                                      Event_payload.Log.Client
                                      ("failed to fetch application: "
                                     ^ Printexc.to_string exn)))
                  | _ -> ());
                  let unavailable =
                    json |> member "unavailable" |> to_bool_option
                    |> Option.value ~default:false
                  in
                  let guild_id = json |> member "id" |> to_string_option in
                  let unavailable_actions guild_id =
                    let payload : Event_payload.Guild_unavailable.t =
                      { id = guild_id; guild = snap.guild }
                    in
                    handler_actions c.guild_unavailable_handlers (fun f ->
                        f c payload)
                  in
                  let availability_actions =
                    match event with
                    | Discord_private.P_event.Guild_create when unavailable -> (
                        match guild_id with
                        | Some guild_id ->
                            if mark_unavailable c guild_id then
                              unavailable_actions guild_id
                            else []
                        | None -> [])
                    | Discord_private.P_event.Guild_create -> (
                        match guild_id with
                        | Some guild_id ->
                            if mark_available c guild_id then
                              match guild c guild_id with
                              | Some g ->
                                  handler_actions c.guild_available_handlers
                                    (fun f -> f c g)
                              | None -> []
                            else []
                        | None -> [])
                    | Discord_private.P_event.Guild_delete -> (
                        match guild_id with
                        | Some guild_id ->
                            if unavailable then
                              if mark_unavailable c guild_id then
                                unavailable_actions guild_id
                              else []
                            else begin
                              ignore (mark_available c guild_id);
                              []
                            end
                        | None -> [])
                    | _ -> []
                  in
                  let diff_actions =
                    match event with
                    | Discord_private.P_event.Guild_emojis_update -> (
                        match json |> member "guild_id" |> to_string_option with
                        | Some _ -> (
                            match
                              decode_list_opt c "GUILD_EMOJIS_UPDATE"
                                Emoji.of_yojson json "emojis"
                            with
                            | Some current ->
                                emoji_diff_actions c ~old:snap.emojis ~current
                            | None -> [])
                        | None -> [])
                    | Discord_private.P_event.Guild_stickers_update -> (
                        match json |> member "guild_id" |> to_string_option with
                        | Some _ -> (
                            match
                              decode_list_opt c "GUILD_STICKERS_UPDATE"
                                Sticker.of_yojson json "stickers"
                            with
                            | Some current ->
                                sticker_diff_actions c ~old:snap.stickers
                                  ~current
                            | None -> [])
                        | None -> [])
                    | _ -> []
                  in
                  let member_available_actions =
                    List.concat
                      (List.map
                         (fun (guild_id, member) ->
                           let payload : Event_payload.Guild_member_available.t
                               =
                             { guild_id; member }
                           in
                           handler_actions c.guild_member_available_handlers
                             (fun f -> f c payload))
                         available_members)
                  in
                  let generic_actions =
                    match event with
                    | Discord_private.P_event.Guild_create when unavailable ->
                        []
                    | _ ->
                        let handlers =
                          match
                            Hashtbl.find_opt (Atomic.get c.handlers) event
                          with
                          | Some l -> l
                          | None -> []
                        in
                        actions_of_handlers handlers (fun f -> f c snap json)
                  in
                  fork_event_worker ~sw
                    ~event:(Discord_private.P_event.to_string event)
                    (availability_actions @ member_available_actions
                   @ diff_actions @ generic_actions)
            in
            let rec spawn = function
              | [] -> ()
              | i :: rest ->
                  if i >= info.sessions_remaining && not !session_limit_waited
                  then begin
                    session_limit_waited := true;
                    let message =
                      Printf.sprintf
                        "discordml: gateway session start limit: %d session(s) \
                         remaining for %d shard(s); starting the allowed \
                         shards and waiting %.0fs before the rest"
                        info.sessions_remaining num_shards
                        info.sessions_reset_after
                    in
                    prerr_endline message;
                    emit_log c.warn_handlers c Event_payload.Log.Client message;
                    Eio.Time.sleep clock info.sessions_reset_after
                  end;
                  let shard =
                    Discord_private.P_shard.connect ~url:info.url ~id:i
                      ~num_shards ~token ~intents:c.intents
                  in
                  Eio.Mutex.use_rw ~protect:true c.shards_mutex (fun () ->
                      Hashtbl.replace c.shards i shard);
                  Eio.Fiber.fork ~sw (fun () ->
                      Fun.protect
                        ~finally:(fun () ->
                          Eio.Mutex.use_rw ~protect:true c.shards_mutex
                            (fun () -> Hashtbl.remove c.shards i))
                        (fun () ->
                          Discord_private.P_shard.run
                            ~on_event:(fun shard event ->
                              dispatch_shard_event ~sw c shard event)
                            ~net ~dispatch clock shard));
                  if (i + 1) mod info.max_concurrency = 0 && rest <> [] then
                    Eio.Time.sleep clock 5.;
                  spawn rest
            in
            spawn shard_ids
          with Destroyed -> ())

    let start ~(env : Eio_unix.Stdenv.base) (c : t) (token : string) : unit =
      start_with_shards ~env c token

    let start_shard ~(env : Eio_unix.Stdenv.base) (c : t) (token : string)
        ~(shard_id : int) ~(shard_count : int) : unit =
      start_with_shards ~env ~shard_ids:[ shard_id ] ~num_shards:shard_count c
        token
  end :
    Client)
