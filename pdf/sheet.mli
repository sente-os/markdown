(** A part of a drawing as a page of paper: what is put on it, in a PDF's
    points, from the page's bottom up. *)

type words = {
  text : string;
  face : Guitype.Drawing.face;
  bold : bool;
  size : float;
  color : int;  (** [0xRRGGBB]. *)
  at : Guitype.Drawing.point;  (** The start of their baseline. *)
}

type t =
  | Code of string  (** Outlines and fills, as a PDF's operators. *)
  | Words of words
  | Show of { file : string; frame : Guitype.Drawing.rect }
      (** A picture, its [top] over its [bottom]. *)
  | Link of string * Guitype.Drawing.rect

type paper = { width : float; height : float; margin : float }
(** [margin] is above and below what is drawn. *)

val room : paper -> float
(** How high what is drawn on it may be. *)

val height_of : paper -> from:float -> float -> float
(** Where on a page drawn from [from] a height of the drawing is. *)

val of_drawing :
  paper ->
  from:float ->
  upto:float ->
  measure:
    (bold:bool -> face:Guitype.Drawing.face -> size:float -> string -> float) ->
  number:int option ->
  string Guitype.Drawing.t list ->
  t list
(** What of the drawing is between [from] and [upto], black on white whatever
    the system's colours, with the page's number at its foot if it has one. An
    area is a link to its address. *)
