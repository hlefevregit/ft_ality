(* main.ml — Point d'entrée du programme *)

(*
	Point d'entrée global :
	1) Lire le chemin du fichier grammaire depuis la ligne de commande
	2) Parser le fichier
	3) Construire l'automate
	4) Lancer la boucle interactive
*)

let get_grammar_path () =
		if Array.length Sys.argv < 2 then begin
			print_endline "Usage: ./ft_ality <grammar_file>";
			print_endline "Exemple: ./ft_ality grammars/mk9.grm";
			exit 1
		end else
			Sys.argv.(1)

let () =
		let path = get_grammar_path () in
		let grammar =
			if Sys.file_exists path then
				Parser.parse_file path
			else begin
				print_endline ("Erreur: fichier introuvable: " ^ path);
				exit 1
			end
		in
		let rules_as_tokens =
			List.map
				(fun (r : Types.rule) -> (r.sequence, r.move_name))
				grammar.Types.rules
		in
		let automaton = Automaton.train_all Types.empty_automaton rules_as_tokens in
		print_endline "";
		print_endline "========================================";
		print_endline "  FT_ALITY • AUTOMATE PRÊT";
		print_endline "========================================";
		print_endline ("Rules chargées: " ^ string_of_int (List.length grammar.Types.rules));
		Parser.print_mappings grammar.Types.mappings;
		Run.start automaton grammar.Types.mappings