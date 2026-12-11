(** What undo goes back through: each state of a document, a run of typing in
    one word being one. *)

type t

val start : Format.t -> t
val now : t -> Format.t

val typed : Format.t -> t -> t
(** What the user typed or selected. *)

val changed : Format.t -> t -> t
(** What a tool made, always a state of its own. *)

val undo : t -> t option
val redo : t -> t option
