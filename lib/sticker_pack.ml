module type Sticker_pack = sig
  type t

  val id : t -> string
  val stickers : t -> Sticker.t list
  val name : t -> string
  val sku_id : t -> string
  val cover_sticker_id : t -> string option
  val description : t -> string
  val banner_asset_id : t -> string option
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
end

include (
  struct
    type t = {
      id : string;
      stickers : Sticker.t list;
      name : string;
      sku_id : string;
      cover_sticker_id : string option;
      description : string;
      banner_asset_id : string option;
    }
    [@@deriving show, eq]

    let id (p : t) : string = p.id
    let stickers (p : t) : Sticker.t list = p.stickers
    let name (p : t) : string = p.name
    let sku_id (p : t) : string = p.sku_id
    let cover_sticker_id (p : t) : string option = p.cover_sticker_id
    let description (p : t) : string = p.description
    let banner_asset_id (p : t) : string option = p.banner_asset_id

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let stickers =
          match json |> member "stickers" with
          | `List values ->
              List.filter_map
                (fun value ->
                  match Sticker.of_yojson value with
                  | Ok sticker -> Some sticker
                  | Error _ -> None)
                values
          | _ -> []
        in
        Ok
          {
            id = json |> member "id" |> to_string;
            stickers;
            name =
              json |> member "name" |> to_string_option
              |> Option.value ~default:"";
            sku_id =
              json |> member "sku_id" |> to_string_option
              |> Option.value ~default:"";
            cover_sticker_id =
              json |> member "cover_sticker_id" |> to_string_option;
            description =
              json |> member "description" |> to_string_option
              |> Option.value ~default:"";
            banner_asset_id =
              json |> member "banner_asset_id" |> to_string_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
  end :
    Sticker_pack)
