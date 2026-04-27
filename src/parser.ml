(* parser.ml — Lecture et parsing du fichier de grammaire .gmr *)

(*
	Ce module transforme un fichier texte en données utilisables par le programme.
	Le format attendu est volontairement simple :
	- mapping simple :    a: punch
	- règle séquence :    punch,kick: uppercut

	Idée générale :
	1) Lire le fichier ligne par ligne
	2) Nettoyer les espaces
	3) Décider si la ligne est un mapping ou une règle
	4) Construire la structure Types.grammar
*)

(* Supprime les espaces en début et fin de string.
	Equivalent du "trim" de nombreuses bibliothèques. *)
let trim str =
	let n = String.length str in
	let rec left i =
		if i = n then n
		else if str.[i] = ' ' then left (i + 1)
		else i
	in
	let rec right i =
		if i = 0 then 0
		else if str.[i - 1] = ' ' then right (i - 1)
		else i
	in
	let l = left 0 in
	let r = right n in
	if l >= r then "" else String.sub str l (r - l)

(* Découpe une string sur un caractère délimiteur.
	Exemple: split_on "a,b,c" ','  -> ["a"; "b"; "c"] *)
let split_on str delim =
	let n = String.length str in
	let rec aux i acc start =
		if i = n then
		List.rev (String.sub str start (i - start) :: acc)
		else if str.[i] = delim then
		aux (i + 1) (String.sub str start (i - start) :: acc) (i + 1)
		else
		aux (i + 1) acc start
	in
	aux 0 [] 0

(*
	Une clé de mapping est une touche simple (ex: "a", "space", "up").
	Si la partie gauche contient '[' ou ',' on considère plutôt une séquence.
*)
let is_mapping_key str =
	not (String.contains str '[') &&
	not (String.contains str ',')

(*
	Parse une seule ligne du fichier.
	On utilise un type polymorphe variant pour expliciter le résultat :
	- `Mapping m : un mapping touche -> symbole
	- `Rule r    : une règle séquence -> move
	- `Invalid   : ligne vide/mal formée/ignorée
*)
let parse_line line =
	match split_on line ':' with
	| [left; right] ->
		let left  = trim left in
		let right = trim right in
		if left = "" || right = "" then
			`Invalid
		else if is_mapping_key left then
			`Mapping Types.{ key = left; symbol = right }
		else
			let sequence = List.map trim (split_on left ',') in
			`Rule Types.{ sequence; move_name = right }
	| _ -> `Invalid

(*
	Lit et parse un fichier .gmr, puis retourne une valeur Types.grammar.
	Le parseur est permissif : les lignes invalides sont ignorées plutôt que
	faire échouer tout le programme.
*)
let parse_file path =
	let chan = open_in path in
	(* Fonction récursive de lecture :
		mappings accumule les associations touche -> symbole,
		rules accumule les séquences -> move_name.
	*)
	let rec read_lines mappings rules =
		match input_line chan with
		| line ->
			let line = trim line in
			if line = "" then
			read_lines mappings rules
			else
			begin match parse_line line with
			| `Mapping m -> read_lines (m :: mappings) rules
			| `Rule r    -> read_lines mappings (r :: rules)
			| `Invalid   -> read_lines mappings rules
			end
		| exception End_of_file ->
			close_in chan;
			Types.{
			mappings = List.rev mappings;
			rules    = List.rev rules;
			}
	in
	read_lines [] []

(* Affiche les key mappings dans le terminal avec une mise en forme lisible. *)
let print_mappings mappings =
	print_endline "";
	print_endline "========================================";
	print_endline "  FT_ALITY • MAPPINGS CLAVIER CHARGÉS";
	print_endline "========================================";
	List.iter
		(fun (m : Types.mapping) ->
		print_endline ("  [" ^ m.key ^ "]  =>  " ^ m.symbol))
		mappings;
	print_endline ("----------------------------------------");
	print_endline ("Total mappings: " ^ string_of_int (List.length mappings));
	print_endline ""