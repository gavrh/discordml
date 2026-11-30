type state = P_voice.state =
  | Disconnected
  | Connecting
  | Connected
  | Reconnecting
  | Closed

type t = P_voice.t

module type Region = sig
  type t = {
    id : string;
    name : string;
    optimal : bool;
    deprecated : bool;
    custom : bool;
  }

  val id : t -> string
  val name : t -> string
  val optimal : t -> bool
  val deprecated : t -> bool
  val custom : t -> bool
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val list : Rest.t -> t list
end

module Region : Region = struct
  type t = {
    id : string;
    name : string;
    optimal : bool;
    deprecated : bool;
    custom : bool;
  }
  [@@deriving show, eq]

  let id (r : t) : string = r.id
  let name (r : t) : string = r.name
  let optimal (r : t) : bool = r.optimal
  let deprecated (r : t) : bool = r.deprecated
  let custom (r : t) : bool = r.custom

  let of_yojson (json : Yojson.Safe.t) : (t, string) result =
    let open Yojson.Safe.Util in
    try
      Ok
        {
          id = json |> member "id" |> to_string;
          name = json |> member "name" |> to_string;
          optimal =
            json |> member "optimal" |> to_bool_option
            |> Option.value ~default:false;
          deprecated =
            json |> member "deprecated" |> to_bool_option
            |> Option.value ~default:false;
          custom =
            json |> member "custom" |> to_bool_option
            |> Option.value ~default:false;
        }
    with
    | Type_error (msg, _) -> Error msg
    | Undefined (msg, _) -> Error msg

  let decode_list (path : string) (resp : string) : t list =
    let json = Yojson.Safe.from_string resp in
    Yojson.Safe.Util.to_list json
    |> List.map (fun json ->
        match of_yojson json with
        | Ok region -> region
        | Error msg -> failwith (path ^ ": " ^ msg))

  let list (rest : Rest.t) : t list =
    let path = "/voice/regions" in
    let code, resp = Rest.request rest Rest.Get path in
    if code < 200 || code >= 300 then
      failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
    decode_list path resp
end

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

module type Received = sig
  type t = P_voice.Received.t

  val user_id : t -> string option
  val ssrc : t -> int
  val sequence : t -> int
  val timestamp : t -> int
  val pcm : t -> int array
end

module Received : Received = P_voice.Received

module type Status = sig
  type t = P_voice.Status.t

  val create : unit -> t
  val opus : t -> bool
  val opus_error : t -> string option
  val dave : t -> bool
  val dave_error : t -> string option
  val dave_protocol_version : t -> int
  val encryption_modes : t -> string list
  val platform : t -> string
  val to_string : t -> string
end

module Status : Status = P_voice.Status
module Rtp = P_voice.Rtp
module Ssrc_map = P_voice.Ssrc_map
module Speaking = P_voice.Speaking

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

let wait_for_state ?(timeout : float option) (voice : t) (state : state) : bool
    =
  P_voice.wait_for_state ?timeout voice state

let wait_connected ?(timeout : float option) (voice : t) : bool =
  P_voice.wait_connected ?timeout voice

let try_receive (voice : t) : Received.t option = P_voice.try_receive voice
let receive (voice : t) : Received.t = P_voice.receive voice

let ssrc_user (voice : t) (ssrc : int) : string option =
  P_voice.ssrc_user voice ssrc

let user_ssrc (voice : t) (user_id : string) : int option =
  P_voice.user_ssrc voice user_id

let is_speaking (voice : t) (ssrc : int) : bool = P_voice.is_speaking voice ssrc

let set_receive_enabled (voice : t) (enabled : bool) : unit =
  P_voice.set_receive_enabled voice enabled

let receive_enabled (voice : t) : bool = P_voice.receive_enabled voice
