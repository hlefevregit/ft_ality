(* ===================================================================
	 main.ml — Point d'entrée du programme
	 
	 Ce fichier est le chef d'orchestre : il lit les arguments,
	 lance le parsing, construit l'automate, et démarre le run.
	 
	 En OCaml, le "main" n'est pas une fonction spéciale — c'est
	 simplement le code au top-level du dernier fichier compilé.
	 Les expressions s'exécutent dans l'ordre où elles apparaissent.
	 =================================================================== *)


(* -------------------------------------------------------------------
	 Gestion des arguments de la ligne de commande
	 
	 Le programme s'utilise ainsi :
		 ./ft_ality grammars/mk9.gmr
	 
	 Sys.argv est un tableau de strings :
	 - Sys.argv.(0) = le nom du programme ("./ft_ality")
	 - Sys.argv.(1) = le premier argument (le chemin du .gmr)
	 ------------------------------------------------------------------- *)
let get_grammar_path () =
		if Array.length Sys.argv < 2 then begin
			(* Pas d'argument fourni : on affiche l'usage et on quitte *)
			print_endline "Usage: ./ft_ality <grammar_file>";
			exit 1
		end else
			Sys.argv.(1)


(* -------------------------------------------------------------------
	 Pipeline principal
	 
	 1. Lire le chemin du fichier .gmr
	 2. Parser le fichier → grammar (mappings + rules)
	 3. Construire l'automate depuis les règles
	 4. Afficher les key mappings
	 5. Lancer la boucle de run
	 ------------------------------------------------------------------- *)

let () =
		(* Étape 1 : récupérer le chemin du fichier de grammaire *)
		let path = get_grammar_path () in

		(* Étape 2 : parser le fichier .gmr
			parse_file lit le fichier ligne par ligne et retourne
			une valeur de type Types.grammar *)
		let grammar =
			match Sys.file_exists path with  (* on vérifie que le fichier existe *)
			| true  -> Parser.parse_file path
			| false ->
					print_endline ("Error: file not found: " ^ path);
					exit 1
		in

		(* Étape 3 : construire l'automate depuis les règles
			
			On convertit d'abord les règles en paires (tokens, move_name)
			puis on entraîne l'automate sur toutes ces paires.
			
			List.map transforme une liste en appliquant une fonction
			à chaque élément :
				map f [a; b; c] = [f a; f b; f c] *)
		let rules_as_tokens =
			List.map
				(fun r -> (r.Types.sequence, r.Types.move_name))
				grammar.Types.rules
		in
		let automaton = Automaton.train_all Types.empty_automaton rules_as_tokens in

		(* Étape 4 : afficher les key mappings comme dans l'exemple du sujet *)
		Parser.print_mappings grammar.Types.mappings;

		(* Étape 5 : lancer la boucle de run
			Le programme reste bloqué ici jusqu'à la fin (Ctrl+D ou fermeture) *)
		Run.start automaton grammar.Types.mappings