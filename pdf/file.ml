module D = Guitype.Drawing

type error = [ `Fonts | `File ]

let error_to_string : error -> string = function
  | `Fonts -> "The system's Noto Sans fonts were not found."
  | `File -> "The file could not be written."

type heading = { level : int; title : string; top : float }

type page = {
  from : float;
  upto : float;
  headings : heading list;
  drawing : string D.t list;
}

type measure = bold:bool -> face:D.face -> size:float -> string -> float

(* A file being written, until it is closed, and one of its fonts. *)
type t
type font = int

external create : string -> string -> t option = "pdf_create"
external font : t -> string -> font option = "pdf_font"

(* How wide a character is in a font of size 1, if the font has it. *)
external advance : t -> font -> string -> float option = "pdf_advance"

(* The file a picture is read from, perhaps one made of it, and its size. *)
external picture : t -> string -> (string * float * float) option
  = "pdf_picture"

external begin_page : t -> float -> float -> unit = "pdf_begin_page"
external code : t -> string -> bool = "pdf_code"

external words : t -> font -> D.point * float * int -> string -> bool
  = "pdf_words"

external show : t -> string -> D.rect -> bool = "pdf_show"
external link : t -> string -> D.rect -> bool = "pdf_link"
external heading : t -> int -> string -> float -> unit = "pdf_heading"
external end_page : t -> bool = "pdf_end_page"
external close : t -> bool = "pdf_close"

let fonts_folder = "/boot/system/data/fonts/ttfonts"

let name ~bold ~(face : D.face) =
  match (face, bold) with
  | Regular, false -> "NotoSans-Regular.ttf"
  | Regular, true -> "NotoSans-Bold.ttf"
  | Italic, false -> "NotoSans-Italic.ttf"
  | Italic, true -> "NotoSans-BoldItalic.ttf"
  | Fixed, false -> "NotoSansMono-Regular.ttf"
  | Fixed, true -> "NotoSansMono-Bold.ttf"

(* For the characters a text's own font lacks: every regular face there is. *)
let others () =
  let rank name =
    if String.starts_with ~prefix:"NotoSans-" name then 0
    else if String.starts_with ~prefix:"NotoSansMono-" name then 1
    else if String.starts_with ~prefix:"NotoSansSymbols" name then 2
    else 3
  in
  match Sys.readdir fonts_folder with
  | exception Sys_error _ -> []
  | names ->
      List.filter
        (fun name ->
          List.exists
            (fun suffix -> String.ends_with ~suffix name)
            [ "-Regular.ttf"; "-Regular.otf"; "-Regular.ttc" ])
        (Array.to_list names)
      |> List.sort (fun a b ->
          match Int.compare (rank a) (rank b) with
          | 0 -> String.compare a b
          | order -> order)

type cut = { font : font; text : string; width : float }

(* A text in the pieces each font writes, as wide as a font of size 1. *)
let cutter file =
  let opened = Hashtbl.create 16 and found = Hashtbl.create 256 in
  let font_of name =
    match Hashtbl.find_opt opened name with
    | Some font -> font
    | None ->
        let font = font file (Filename.concat fonts_folder name) in
        Hashtbl.replace opened name font;
        font
  in
  let others = lazy (others ()) in
  let look name char =
    let in_font name =
      Option.bind (font_of name) (fun font ->
          Option.map (fun width -> (font, width)) (advance file font char))
    in
    match in_font name with
    | Some found -> Some found
    | None -> List.find_map in_font (Lazy.force others)
  in
  let of_char name char =
    let code = Uchar.to_int char in
    let key = name ^ " " ^ Int.to_string code in
    match Hashtbl.find_opt found key with
    | Some found -> found
    | None ->
        let cut =
          (* What joins characters, or says how one looks, is not one. *)
          if code = 0x200d || code = 0xfe0e || code = 0xfe0f then None
          else
            let b = Buffer.create 4 in
            Buffer.add_utf_8_uchar b char;
            let drawn text =
              Option.map
                (fun (font, width) -> { font; text; width })
                (look name text)
            in
            match drawn (Buffer.contents b) with
            | Some cut -> Some cut
            | None ->
                (* A box, for one no font has. *)
                drawn "\u{25a1}"
        in
        Hashtbl.replace found key cut;
        cut
  in
  fun ~bold ~face text ->
    let name = name ~bold ~face in
    let size = String.length text in
    let rec next at cuts =
      if at >= size then List.rev cuts
      else
        let decoded = String.get_utf_8_uchar text at in
        let at = at + Uchar.utf_decode_length decoded in
        match (of_char name (Uchar.utf_decode_uchar decoded), cuts) with
        | None, _ -> next at cuts
        | Some cut, last :: before when Int.equal last.font cut.font ->
            let text = last.text ^ cut.text
            and width = last.width +. cut.width in
            next at ({ cut with text; width } :: before)
        | Some cut, _ -> next at (cut :: cuts)
    in
    next 0 []

let write file ~(paper : Sheet.paper) pages =
  let cuts = cutter file in
  let measure ~bold ~face ~size text =
    List.fold_left
      (fun width cut -> width +. (cut.width *. size))
      0. (cuts ~bold ~face text)
  in
  let read = Hashtbl.create 16 in
  let picture name =
    match Hashtbl.find_opt read name with
    | Some found -> found
    | None ->
        let found =
          Option.map
            (fun (file, width, height) : D.picture ->
              { file; kept = 0.; width; height })
            (picture file name)
        in
        Hashtbl.replace read name found;
        found
  in
  let put : Sheet.t -> bool = function
    | Code drawn -> code file drawn
    | Words { text; face; bold; size; color; at = { x; y } } ->
        List.fold_left
          (fun (x, is_written) cut ->
            ( x +. (cut.width *. size),
              is_written && words file cut.font ({ x; y }, size, color) cut.text
            ))
          (x, true) (cuts ~bold ~face text)
        |> snd
    | Show { file = from; frame } -> show file from frame
    | Link (address, frame) -> link file address frame
  in
  let pages = pages ~measure ~picture in
  let is_numbered = List.compare_length_with pages 1 > 0 in
  List.mapi (fun i page -> (i + 1, page)) pages
  |> List.for_all (fun (number, { from; upto; headings; drawing }) ->
      let number = if is_numbered then Some number else None in
      begin_page file paper.width paper.height;
      let is_written =
        List.for_all put
          (Sheet.of_drawing paper ~from ~upto ~measure ~number drawing)
      in
      List.iter
        (fun { level; title; top } ->
          heading file level title (Sheet.height_of paper ~from top))
        headings;
      end_page file && is_written)

let save path ~title ~paper pages =
  let part = path ^ ".part" in
  let discard () =
    match Sys.remove part with () -> () | exception Sys_error _ -> ()
  in
  if not (Sys.file_exists (Filename.concat fonts_folder "NotoSans-Regular.ttf"))
  then Error `Fonts
  else
    match create part title with
    | None -> Error `File
    | Some file -> (
        match write file ~paper pages with
        | exception e ->
            let trace = Printexc.get_raw_backtrace () in
            ignore (close file : bool);
            discard ();
            Printexc.raise_with_backtrace e trace
        | is_written -> (
            let is_whole = close file && is_written in
            if not is_whole then (
              discard ();
              Error `File)
            else
              match Sys.rename part path with
              | () -> Ok ()
              | exception Sys_error _ ->
                  discard ();
                  Error `File))
