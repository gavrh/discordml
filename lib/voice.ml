type state = P_voice.state =
  | Disconnected
  | Connecting
  | Connected
  | Reconnecting
  | Closed

type t = P_voice.t

module type Player = sig
  type state = P_voice.Player.state = Idle | Playing | Paused

  type resource_state = P_voice.Player.resource_state =
    | Pending
    | Playing
    | Paused
    | Finished

  type source = P_voice.Player.source =
    | Pcm of (unit -> int array option)
    | Pcm_frames of int array array
    | Opus of (unit -> string option)
    | Opus_frames of string array

  type resource = P_voice.Player.resource
  type t = P_voice.Player.t

  val create : unit -> t
  val state : t -> state
  val volume : t -> float
  val set_volume : t -> float -> unit
  val current : t -> resource option
  val enqueue : t -> ?metadata:(string * string) list -> source -> resource
  val pause : t -> unit
  val resume : t -> unit
  val skip : t -> unit
  val stop : t -> unit
  val clear : t -> unit
  val seek : t -> int -> bool
  val resource_id : resource -> int
  val resource_state : resource -> resource_state
  val resource_position : resource -> int
  val resource_metadata : resource -> (string * string) list
end

module Player : Player = P_voice.Player

module type Adapter = sig
  type t

  val create : name:string -> (unit -> Player.source) -> t
  val name : t -> string
  val source : t -> Player.source
end

module Adapter : Adapter = struct
  type t = { name : string; source : unit -> Player.source }

  let create ~(name : string) (source : unit -> Player.source) : t =
    { name; source }

  let name (a : t) : string = a.name
  let source (a : t) : Player.source = a.source ()
end

module type Voice = sig
  val guild_id : t -> string
  val channel_id : t -> string
  val state : t -> state
  val ssrc : t -> int option
  val self_mute : t -> bool
  val self_deaf : t -> bool
  val on_state_change : t -> (t -> state -> unit) -> unit
  val play : t -> source:(unit -> int array option) -> unit
  val set_self_mute : t -> bool -> unit
  val set_self_deaf : t -> bool -> unit
  val leave : t -> unit
end

include (P_voice : Voice)

let player (voice : t) : Player.t = P_voice.player voice
