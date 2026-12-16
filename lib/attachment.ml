module type Attachment = sig
  type t

  module Upload : sig
    type t

    val create :
      ?content_type:string ->
      ?description:string ->
      ?spoiler:bool ->
      ?flags:int ->
      name:string ->
      string ->
      t

    val of_path :
      ?content_type:string ->
      ?description:string ->
      ?spoiler:bool ->
      ?flags:int ->
      name:string ->
      string ->
      t

    val of_buffer :
      ?content_type:string ->
      ?description:string ->
      ?spoiler:bool ->
      ?flags:int ->
      name:string ->
      Buffer.t ->
      t

    val of_cstruct :
      ?content_type:string ->
      ?description:string ->
      ?spoiler:bool ->
      ?flags:int ->
      name:string ->
      Cstruct.t ->
      t

    val name : t -> string
    val content : t -> string
    val content_type : t -> string option
    val description : t -> string option
    val spoiler : t -> bool
    val flags : t -> int option
    val to_yojson : ?id:string -> t -> Yojson.Safe.t
    val pp : Format.formatter -> t -> unit
    val show : t -> string
  end

  val create : ?content_type:string -> name:string -> string -> t
  val id : t -> string option
  val name : t -> string
  val content : t -> string
  val content_type : t -> string option
  val description : t -> string option
  val size : t -> int option
  val url : t -> string option
  val proxy_url : t -> string option
  val height : t -> int option
  val width : t -> int option
  val ephemeral : t -> bool
  val duration : t -> int option
  val waveform : t -> string option
  val flags : t -> int option
  val expires_at : t -> float option
  val is_expired : now:float -> t -> bool
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val pp : Format.formatter -> t -> unit
  val show : t -> string
end

include (
  struct
    module Upload = struct
      type t = {
        name : string;
        content : string;
        content_type : string option;
        description : string option;
        spoiler : bool;
        flags : int option;
      }
      [@@deriving show]

      let create ?content_type ?description ?(spoiler = false) ?flags ~name
          (content : string) : t =
        { name; content; content_type; description; spoiler; flags }

      let of_path ?content_type ?description ?spoiler ?flags ~name
          (path : string) : t =
        let content =
          try In_channel.with_open_bin path In_channel.input_all
          with Sys_error message ->
            failwith
              (Printf.sprintf "attachment: failed to read %s: %s" path message)
        in
        create ?content_type ?description ?spoiler ?flags ~name content

      let of_buffer ?content_type ?description ?spoiler ?flags ~name
          (buffer : Buffer.t) : t =
        create ?content_type ?description ?spoiler ?flags ~name
          (Buffer.contents buffer)

      let of_cstruct ?content_type ?description ?spoiler ?flags ~name
          (cstruct : Cstruct.t) : t =
        create ?content_type ?description ?spoiler ?flags ~name
          (Cstruct.to_string cstruct)

      let name (upload : t) : string = upload.name
      let content (upload : t) : string = upload.content
      let content_type (upload : t) : string option = upload.content_type
      let description (upload : t) : string option = upload.description
      let spoiler (upload : t) : bool = upload.spoiler
      let flags (upload : t) : int option = upload.flags

      let to_yojson ?id (upload : t) : Yojson.Safe.t =
        let flags =
          match (upload.spoiler, upload.flags) with
          | false, None -> []
          | true, None -> [ ("flags", `Int 8) ]
          | false, Some flags -> [ ("flags", `Int flags) ]
          | true, Some flags -> [ ("flags", `Int (Int.logor flags 8)) ]
        in
        let description =
          match upload.description with
          | Some description -> [ ("description", `String description) ]
          | None -> []
        in
        `Assoc
          ((match id with Some id -> [ ("id", `String id) ] | None -> [])
          @ [ ("filename", `String upload.name) ]
          @ description @ flags)
    end

    type t = {
      name : string;
      content : string;
      content_type : string option;
      id : string option;
      description : string option;
      size : int option;
      url : string option;
      proxy_url : string option;
      height : int option;
      width : int option;
      ephemeral : bool;
      duration : int option;
      waveform : string option;
      flags : int option;
    }
    [@@deriving show]

    let create ?content_type ~name (content : string) : t =
      {
        name;
        content;
        content_type;
        id = None;
        description = None;
        size = None;
        url = None;
        proxy_url = None;
        height = None;
        width = None;
        ephemeral = false;
        duration = None;
        waveform = None;
        flags = None;
      }

    let id (a : t) : string option = a.id
    let name (a : t) : string = a.name
    let content (a : t) : string = a.content
    let content_type (a : t) : string option = a.content_type
    let description (a : t) : string option = a.description
    let size (a : t) : int option = a.size
    let url (a : t) : string option = a.url
    let proxy_url (a : t) : string option = a.proxy_url
    let height (a : t) : int option = a.height
    let width (a : t) : int option = a.width
    let ephemeral (a : t) : bool = a.ephemeral
    let duration (a : t) : int option = a.duration
    let waveform (a : t) : string option = a.waveform
    let flags (a : t) : int option = a.flags

    let expires_at (a : t) : float option =
      let parse value =
        match Int64.of_string_opt ("0x" ^ value) with
        | Some timestamp -> Some (Int64.to_float timestamp)
        | None -> None
      in
      match a.url with
      | None -> None
      | Some url -> (
          match
            Uri.of_string url |> fun uri -> Uri.get_query_param uri "ex"
          with
          | None -> None
          | Some value -> parse value)

    let is_expired ~(now : float) (a : t) : bool =
      match expires_at a with
      | None -> true
      | Some timestamp -> timestamp <= now

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            name = json |> member "filename" |> to_string;
            content = "";
            content_type = json |> member "content_type" |> to_string_option;
            id = json |> member "id" |> to_string_option;
            description = json |> member "description" |> to_string_option;
            size = json |> member "size" |> to_int_option;
            url = json |> member "url" |> to_string_option;
            proxy_url = json |> member "proxy_url" |> to_string_option;
            height = json |> member "height" |> to_int_option;
            width = json |> member "width" |> to_int_option;
            ephemeral =
              json |> member "ephemeral" |> to_bool_option
              |> Option.value ~default:false;
            duration = json |> member "duration" |> to_int_option;
            waveform = json |> member "waveform" |> to_string_option;
            flags = json |> member "flags" |> to_int_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
  end :
    Attachment)
