(* ===================================================================
   parser.ml — Lecture et parsing du fichier de grammaire .gmr
   
   Ce module transforme un fichier texte brut en une valeur de
   type grammar utilisable par le reste du programme.
   
   Pipeline :
	 fichier .gmr  →  lignes  →  tokens  →  grammar
   =================================================================== *)


(* -------------------------------------------------------------------
   SECTION 1 : Manipulation de strings
   
   OCaml n'a pas de split/trim dans sa stdlib de base (les modules
   autorisés sont limités). On les réimplémente proprement.
   ------------------------------------------------------------------- *)


(* Supprime les espaces en début et fin de string.
   
   On cherche le premier caractère non-espace depuis la gauche (left),
   et le premier depuis la droite (right), puis on extrait la
   sous-chaîne entre les deux.
   
   Exemple :
	 trim "  [BP]  " → "[BP]"
	 trim "Claw Slam" → "Claw Slam"
*)
let trim str =
	let n = String.length str in
	(* Cherche le premier indice non-espace depuis la gauche *)
	let rec left i =
		if i = n then n
		else if str.[i] = ' ' then left (i + 1)
		else i
	in
	(* Cherche le premier indice non-espace depuis la droite *)
	let rec right i =
		if i = 0 then 0
		else if str.[i - 1] = ' ' then right (i - 1)
		else i
	in
	let l = left 0 in
	let r = right n in
	if l >= r then "" else String.sub str l (r - l)


(* Découpe une string en liste de sous-strings sur un caractère délimiteur.
   
   On parcourt la string caractère par caractère avec un accumulateur.
   Quand on trouve le délimiteur, on ajoute la portion courante à
   l'accumulateur et on repart d'un nouveau début.
   
   Exemple :
	 split_on "[BP],[FP],[FK]" ','  → ["[BP]"; "[FP]"; "[FK]"]
	 split_on "D:[BP]"         ':'  → ["D"; "[BP]"]
*)
let split_on str delim =
	let n = String.length str in
	let rec aux i acc start =
		if i = n then
		(* Fin de string : on ajoute le dernier morceau et on inverse
			la liste (elle a été construite à l'envers avec ::) *)
		List.rev (String.sub str start (i - start) :: acc)
		else if str.[i] = delim then
		(* On a trouvé le délimiteur : on sauvegarde le morceau courant *)
		aux (i + 1) (String.sub str start (i - start) :: acc) (i + 1)
		else
		(* Caractère normal : on continue *)
		aux (i + 1) acc start
	in
	aux 0 [] 0


(* -------------------------------------------------------------------
   SECTION 2 : Identifier le type d'une ligne
   
   Un fichier .gmr contient deux types de lignes :
   
   1. Key mapping : "D:[BP]"  → touche simple à gauche du ':'
   2. Règle combo : "[BP],[FP]:Saibot Blast" → séquence à gauche
   
   La distinction : un mapping key ne contient ni '[' ni ','
   ------------------------------------------------------------------- *)


(* Retourne true si la string ressemble à une touche physique simple.
   Une touche physique ne contient pas de '[' (symbole logique)
   ni de ',' (séparateur de séquence). *)
let is_mapping_key str =
	not (String.contains str '[') &&
	not (String.contains str ',')


(* Parse une ligne du fichier .gmr.
   
   On utilise des variants polymorphes (avec le backtick `)
   pour retourner trois cas possibles sans définir un type complet :
   - `Mapping m  : c'est un mapping clavier
   - `Rule r     : c'est une règle de combo
   - `Invalid    : ligne mal formée, on l'ignore
   
   Les variants polymorphes sont pratiques pour des types locaux
   et temporaires comme ici, où on n'a pas besoin d'un type nommé.
*)
let parse_line line =
	match split_on line ':' with
	| [left; right] ->
		let left  = trim left in
		let right = trim right in
		if left = "" || right = "" then
			`Invalid
		else if is_mapping_key left then
			(* C'est un mapping : "D" → "[BP]" *)
			`Mapping Types.{ key = left; symbol = right }
		else
			(* C'est une règle : on split la séquence sur ',' *)
			let sequence = List.map trim (split_on left ',') in
			`Rule Types.{ sequence; move_name = right }
	| _ ->
		(* Pas exactement un ':' dans la ligne : on ignore *)
		`Invalid


(* -------------------------------------------------------------------
   SECTION 3 : Lecture du fichier
   
   Le sujet insiste sur le traitement ONLINE : on lit et traite
   ligne par ligne, sans jamais tout charger en mémoire.
   ------------------------------------------------------------------- *)


(* Lit et parse un fichier .gmr, retourne une grammar.
   
   On utilise une fonction récursive qui lit une ligne à la fois
   et accumule les mappings et les règles séparément.
   
   L'exception End_of_file est capturée directement dans le
   pattern match avec la syntaxe "| exception ..." — c'est
   la façon idiomatique de gérer la fin de fichier en OCaml.
*)
let parse_file path =
	let chan = open_in path in
	let rec read_lines mappings rules =
		match input_line chan with
		| line ->
			let line = trim line in
			if line = "" then
			(* Ligne vide : on ignore et on continue *)
			read_lines mappings rules
			else
			begin match parse_line line with
			| `Mapping m ->
				(* On ajoute le mapping à l'accumulateur *)
				read_lines (m :: mappings) rules
			| `Rule r ->
				(* On ajoute la règle à l'accumulateur *)
				read_lines mappings (r :: rules)
			| `Invalid ->
				(* Ligne non reconnue : on ignore silencieusement *)
				read_lines mappings rules
			end
	| exception End_of_file ->
		(* Fin du fichier : on ferme le channel et on retourne
		   la grammar. List.rev remet les listes dans l'ordre
		   original (elles ont été construites à l'envers). *)
		close_in chan;
		Types.{
		  mappings = List.rev mappings;
		  rules    = List.rev rules;
		}
	in
	read_lines [] []


(* -------------------------------------------------------------------
   SECTION 4 : Extraction des key mappings depuis la grammaire
   
   Pour l'affichage initial ("Key mappings:"), on a besoin de
   lister les associations touche → symbole lisibles par l'utilisateur.
   ------------------------------------------------------------------- *)


(* Affiche les key mappings dans le terminal.
   
   List.iter applique une fonction à chaque élément d'une liste
   sans retourner de valeur — c'est l'outil standard pour les
   effets de bord comme l'affichage. *)
let print_mappings mappings =
	print_endline "Key mappings:";
	List.iter
		(fun m -> print_endline (m.Types.key ^ " -> " ^ m.Types.symbol))
		mappings;
	print_endline "----------------------"