(* config.ml — Runtime configuration
   Edit this file to change behaviour, then recompile. *)

(* Inactivity delay in milliseconds before the automaton resets to state 0.
   The timer restarts on every recognised keypress. *)
let reset_delay_ms = 2000
