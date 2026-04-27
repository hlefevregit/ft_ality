(* types.ml — Définitions des types partagés *)

(*
	Ce fichier centralise les structures de données utilisées partout.
	Le but est d'avoir un "contrat" commun entre parser, automate, run, display.
*)

type mapping = {
	key    : string;
	symbol : string;
}

(*
	Un mapping associe une touche clavier physique à un symbole logique.
	Exemple: key="a", symbol="punch"
*)

type rule = {
	sequence  : string list;
	move_name : string;
}

(*
	Une règle définit une séquence de symboles qui déclenche un move.
	Exemple: ["down"; "forward"; "punch"] -> "hadoken"
*)

type grammar = {
	mappings : mapping list;
	rules    : rule list;
}

(*
	La grammaire est le contenu complet d'un fichier .gmr après parsing.
*)

type automaton = {
	transitions : (int * string * int) list;
	finals      : (int * string list) list;
	current     : int;
	next_id     : int;
}

(*
	L'automate est un graphe orienté :
	- transitions : (source, symbole, destination)
	- finals      : états qui valident un ou plusieurs moves
	- current     : état courant pendant l'exécution
	- next_id     : prochain identifiant d'état à créer à l'entraînement
*)

let empty_automaton : automaton = {
	transitions = ([] : (int * string * int) list);
	finals      = ([] : (int * string list) list);
	current     = 0;
	next_id     = 1;
}