module type Embed_builder = sig
  type t = Embed.t

  val create : unit -> t
  val title : string -> t -> t
  val description : string -> t -> t
  val url : string -> t -> t
  val timestamp : string -> t -> t
  val color : int -> t -> t
  val footer : ?icon_url:string -> string -> t -> t
  val image : string -> t -> t
  val thumbnail : string -> t -> t
  val author : ?url:string -> ?icon_url:string -> string -> t -> t
  val add_field : ?inline:bool -> string -> string -> t -> t
  val provider : ?name:string -> ?url:string -> t -> t

  val video :
    ?url:string -> ?proxy_url:string -> ?height:int -> ?width:int -> t -> t

  val build : t -> (Embed.t, string) result
  val to_yojson : Embed.t -> Yojson.Safe.t
end

include (
  struct
    type t = Embed.t

    let create () : t =
      {
        title = None;
        type_ = None;
        description = None;
        url = None;
        timestamp = None;
        color = None;
        footer = None;
        image = None;
        thumbnail = None;
        video = None;
        provider = None;
        author = None;
        fields = [];
      }

    let title (value : string) (embed : t) : t =
      { embed with title = Some value }

    let description (value : string) (embed : t) : t =
      { embed with description = Some value }

    let url (value : string) (embed : t) : t = { embed with url = Some value }

    let timestamp (value : string) (embed : t) : t =
      { embed with timestamp = Some value }

    let color (value : int) (embed : t) : t = { embed with color = Some value }

    let footer ?icon_url (text : string) (embed : t) : t =
      {
        embed with
        footer = Some { Embed.Footer.text; icon_url; proxy_icon_url = None };
      }

    let image (value : string) (embed : t) : t =
      {
        embed with
        image =
          Some
            {
              Embed.Image.url = value;
              proxy_url = None;
              height = None;
              width = None;
            };
      }

    let thumbnail (value : string) (embed : t) : t =
      {
        embed with
        thumbnail =
          Some
            {
              Embed.Image.url = value;
              proxy_url = None;
              height = None;
              width = None;
            };
      }

    let author ?url ?icon_url (name : string) (embed : t) : t =
      {
        embed with
        author =
          Some { Embed.Author.name; url; icon_url; proxy_icon_url = None };
      }

    let add_field ?(inline = false) (name : string) (value : string) (embed : t)
        : t =
      let field : Embed.Field.t = { Embed.Field.name; value; inline } in
      { embed with fields = embed.fields @ [ field ] }

    let provider ?name ?url (embed : t) : t =
      { embed with provider = Some { Embed.Provider.name; url } }

    let video ?url ?proxy_url ?height ?width (embed : t) : t =
      { embed with video = Some { Embed.Video.url; proxy_url; height; width } }

    let ( let* ) = Result.bind

    let check_optional_length (name : string) (limit : int)
        (value : string option) : (unit, string) result =
      match value with
      | Some value when String.length value > limit ->
          Error (Printf.sprintf "%s must be at most %d characters" name limit)
      | _ -> Ok ()

    let check_required_length (name : string) (limit : int) (value : string) :
        (unit, string) result =
      if String.length value = 0 then Error (name ^ " must not be empty")
      else if String.length value > limit then
        Error (Printf.sprintf "%s must be at most %d characters" name limit)
      else Ok ()

    let check_field (field : Embed.Field.t) : (unit, string) result =
      let* () =
        if String.length field.name = 0 then
          Error "embed field name must not be empty"
        else if String.length field.name > 256 then
          Error "embed field name must be at most 256 characters"
        else Ok ()
      in
      if String.length field.value = 0 then
        Error "embed field value must not be empty"
      else if String.length field.value > 1024 then
        Error "embed field value must be at most 1024 characters"
      else Ok ()

    let total_characters (embed : Embed.t) : int =
      let optional_length = function
        | None -> 0
        | Some value -> String.length value
      in
      let footer_length =
        match Embed.footer embed with
        | None -> 0
        | Some footer -> String.length footer.Embed.Footer.text
      in
      let author_length =
        match Embed.author embed with
        | None -> 0
        | Some author -> String.length author.Embed.Author.name
      in
      let fields_length =
        List.fold_left
          (fun total (field : Embed.Field.t) ->
            total + String.length field.name + String.length field.value)
          0 (Embed.fields embed)
      in
      optional_length (Embed.title embed)
      + optional_length (Embed.description embed)
      + footer_length + author_length + fields_length

    let check_fields_count (count : int) : (unit, string) result =
      if count > 25 then Error "embed fields must be at most 25" else Ok ()

    let validate (embed : Embed.t) : (Embed.t, string) result =
      let* () = check_optional_length "embed title" 256 (Embed.title embed) in
      let* () =
        check_optional_length "embed description" 4096 (Embed.description embed)
      in
      let* () =
        match Embed.color embed with
        | Some color when color < 0 || color > 0xFFFFFF ->
            Error "embed color must be between 0 and 16777215"
        | _ -> Ok ()
      in
      let* () =
        match Embed.footer embed with
        | None -> Ok ()
        | Some footer ->
            check_required_length "embed footer text" 2048 footer.text
      in
      let* () =
        match Embed.author embed with
        | None -> Ok ()
        | Some author ->
            check_required_length "embed author name" 256 author.name
      in
      let* () =
        match Embed.image embed with
        | None -> Ok ()
        | Some image ->
            check_required_length "embed image url" max_int image.url
      in
      let* () =
        match Embed.thumbnail embed with
        | None -> Ok ()
        | Some thumbnail ->
            check_required_length "embed thumbnail url" max_int thumbnail.url
      in
      let* () = check_fields_count (List.length (Embed.fields embed)) in
      let* () =
        List.fold_left
          (fun result field ->
            let* () = result in
            check_field field)
          (Ok ()) (Embed.fields embed)
      in
      let* () =
        let total = total_characters embed in
        if total > 6000 then Error "embed total characters must be at most 6000"
        else Ok ()
      in
      Ok embed

    let build (embed : t) : (Embed.t, string) result = validate embed

    let optional_string (key : string) (value : string option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `String value) ]

    let optional_int (key : string) (value : int option) :
        (string * Yojson.Safe.t) list =
      match value with None -> [] | Some value -> [ (key, `Int value) ]

    let embed_author_to_yojson (author : Embed.Author.t) : Yojson.Safe.t =
      `Assoc
        ([ ("name", `String author.name) ]
        @ optional_string "url" author.url
        @ optional_string "icon_url" author.icon_url
        @ optional_string "proxy_icon_url" author.proxy_icon_url)

    let embed_footer_to_yojson (footer : Embed.Footer.t) : Yojson.Safe.t =
      `Assoc
        ([ ("text", `String footer.text) ]
        @ optional_string "icon_url" footer.icon_url
        @ optional_string "proxy_icon_url" footer.proxy_icon_url)

    let embed_image_to_yojson (image : Embed.Image.t) : Yojson.Safe.t =
      `Assoc
        ([ ("url", `String image.url) ]
        @ optional_string "proxy_url" image.proxy_url
        @ optional_int "height" image.height
        @ optional_int "width" image.width)

    let embed_video_to_yojson (video : Embed.Video.t) : Yojson.Safe.t =
      `Assoc
        (optional_string "url" video.url
        @ optional_string "proxy_url" video.proxy_url
        @ optional_int "height" video.height
        @ optional_int "width" video.width)

    let embed_provider_to_yojson (provider : Embed.Provider.t) : Yojson.Safe.t =
      `Assoc
        (optional_string "name" provider.name
        @ optional_string "url" provider.url)

    let embed_field_to_yojson (field : Embed.Field.t) : Yojson.Safe.t =
      `Assoc
        [
          ("name", `String field.name);
          ("value", `String field.value);
          ("inline", `Bool field.inline);
        ]

    let to_yojson (embed : Embed.t) : Yojson.Safe.t =
      let optional_object key encode = function
        | None -> []
        | Some value -> [ (key, encode value) ]
      in
      `Assoc
        (optional_string "title" (Embed.title embed)
        @ optional_string "type" (Embed.type_ embed)
        @ optional_string "description" (Embed.description embed)
        @ optional_string "url" (Embed.url embed)
        @ optional_string "timestamp" (Embed.timestamp embed)
        @ optional_int "color" (Embed.color embed)
        @ optional_object "footer" embed_footer_to_yojson (Embed.footer embed)
        @ optional_object "image" embed_image_to_yojson (Embed.image embed)
        @ optional_object "thumbnail" embed_image_to_yojson
            (Embed.thumbnail embed)
        @ optional_object "video" embed_video_to_yojson (Embed.video embed)
        @ optional_object "provider" embed_provider_to_yojson
            (Embed.provider embed)
        @ optional_object "author" embed_author_to_yojson (Embed.author embed)
        @
        match Embed.fields embed with
        | [] -> []
        | fields ->
            [ ("fields", `List (List.map embed_field_to_yojson fields)) ])
  end :
    Embed_builder)
