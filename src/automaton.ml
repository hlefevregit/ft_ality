(* automaton.ml — Construction et utilisation de l'automate *)

(*
	Vue d'ensemble :
	- Pendant l'entraînement (train/train_all), on construit un graphe d'états.
	- Pendant l'exécution (step), chaque symbole fait avancer l'état courant.
	- Certains états sont "finaux" : ils déclenchent un ou plusieurs moves.
*)

let find_transition transitions state symbol =
	(* Cherche une arête: state --symbol--> dest *)
	match List.find_opt
		(fun (s, sym, _) -> s = state && sym = symbol)
		transitions
	with
	| Some (_, _, dest) -> Some dest
	| None              -> None

let add_to_finals
	(finals : (int * string list) list)
	(state : int)
	(move_name : string)
	: (int * string list) list =
	(*
		Un état final peut avoir plusieurs moves associés.
		Si l'état existe déjà, on ajoute le move à sa liste.
	*)
	match List.assoc_opt state finals with
	| Some (moves : string list) ->
		(state, move_name :: moves)
		:: List.filter (fun (s, _) -> s <> state) finals
	| None ->
		(state, [move_name]) :: finals

let rec train (auto : Types.automaton) state tokens move_name =
	(*
		Construit le chemin correspondant à une séquence de tokens.
		Exemple: ["down"; "forward"; "punch"]
		- on suit les transitions existantes,
		- sinon on crée un nouvel état + transition.
	*)
	match tokens with
	| [] ->
		(* Fin de séquence : l'état atteint devient final pour ce move. *)
		let new_finals = add_to_finals auto.Types.finals state move_name in
		{ auto with Types.finals = new_finals }
	| token :: rest ->
		begin match find_transition auto.Types.transitions state token with
		| Some next_state ->
			train auto next_state rest move_name
		| None ->
			let new_state = auto.Types.next_id in
			let auto' = { auto with
				Types.transitions = (state, token, new_state) :: auto.Types.transitions;
				Types.next_id     = auto.Types.next_id + 1;
			} in
			train auto' new_state rest move_name
		end

let train_all (automaton : Types.automaton) rules =
	(* Entraîne l'automate avec toutes les règles du fichier grammaire. *)
	List.fold_left
		(fun auto (tokens, move_name) -> train auto 0 tokens move_name)
		automaton
		rules

let step (automaton : Types.automaton) symbol =
	(*
		Fait avancer l'automate d'un symbole.
		Si aucune transition n'existe, on reset sur l'état 0.
	*)
	match find_transition automaton.Types.transitions automaton.Types.current symbol with
	| Some next_state -> { automaton with Types.current = next_state }
	| None            -> { automaton with Types.current = 0 }

let get_moves (automaton : Types.automaton) =
	(* Retourne les moves associés à l'état courant (si final). *)
	match List.assoc_opt automaton.Types.current automaton.Types.finals with
	| Some (moves : string list) -> moves
	| None                       -> []

let reset (automaton : Types.automaton) =
	(* Remet uniquement la position courante à 0. *)
	{ automaton with Types.current = 0 }