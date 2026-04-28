(* run.ml — Boucle principale avec visualisation Tsdl *)

(*
	Ce module pilote l'exécution en temps réel :
	- il attend une touche clavier,
	- traduit cette touche en symbole logique,
	- avance l'automate,
	- affiche les moves détectés.
*)

let translate_key mappings key =
	(* Recherche la touche pressée dans la table de mappings. *)
	match List.find_opt
		(fun (m : Types.mapping) -> m.key = key)
		mappings
	with
	| Some m -> Some m.Types.symbol
	| None   -> None

let print_moves moves =
	print_endline "✨ Move(s) détecté(s):";
	List.iter (fun move -> print_endline ("  • " ^ move)) moves;
	print_endline ""

let print_runtime_help mappings =
	print_endline "========================================";
	print_endline "  FT_ALITY • MODE ENTRAINEMENT";
	print_endline "========================================";
	print_endline "Appuie sur une touche mappée pour avancer.";
	print_endline "Ferme la fenêtre pour quitter.";
	print_endline ("Mappings actifs: " ^ string_of_int (List.length mappings));
	print_endline ""

let rec run_sdl renderer (automaton : Types.automaton) mappings positions deadline =
	Display.draw renderer automaton positions mappings;
	begin match Display.wait_until_deadline deadline with
	| Display.Timeout ->
		(* Inactivity window elapsed: reset and start a fresh deadline. *)
		run_sdl renderer (Automaton.reset automaton) mappings positions
			(Display.make_deadline Config.reset_delay_ms)
	| Display.Key key ->
		begin match translate_key mappings key with
		| None ->
			(* Unmapped key: leave deadline unchanged so the timer keeps running. *)
			run_sdl renderer automaton mappings positions deadline
		| Some symbol ->
			(* Mapped key: advance the automaton and reset the deadline. *)
			print_endline ("⌨️  " ^ key ^ "  ->  " ^ symbol);
			let automaton' = Automaton.step automaton symbol in
			let moves = Automaton.get_moves automaton' in
			if moves <> [] then
				print_moves moves;
			run_sdl renderer automaton' mappings positions
				(Display.make_deadline Config.reset_delay_ms)
		end
	end

let start automaton mappings =
	let (_window, renderer) = Display.init () in
	let positions = Display.compute_positions automaton in
	print_runtime_help mappings;
	Display.draw renderer automaton positions mappings;
	run_sdl renderer automaton mappings positions
		(Display.make_deadline Config.reset_delay_ms)