(** A PDF file, written with PDF-Writer: pages of text in Noto Sans that can be
    selected, pictures, links and bookmarks. The file carries of each font what
    is written in it alone. *)

type error = [ `Fonts | `File ]

val error_to_string : error -> string

type heading = { level : int; title : string; top : float }

type page = {
  from : float;
  upto : float;
  headings : heading list;  (** The file's bookmarks, under one another. *)
  drawing : string Guitype.Drawing.t list;
}
(** What of a drawing one page shows: {!Sheet.of_drawing}. *)

type measure =
  bold:bool -> face:Guitype.Drawing.face -> size:float -> string -> float

val save :
  string ->
  title:string ->
  paper:Sheet.paper ->
  (measure:measure ->
  picture:(string -> Guitype.Drawing.picture option) ->
  page list) ->
  (unit, error) result
(** [save path ~title ~paper pages] writes the file at [path], once whole: one
    that fails leaves what was there. [pages] are drawn with [measure], how wide
    a text is in it, and [picture], the one in a file, at its size in points. *)
