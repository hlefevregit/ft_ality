(* run.ml — Boucle principale d'exécution *)

let translate_key mappings key =
  match List.find_opt
    (fun (m : Types.mapping) -> m.key = key)
    mappings
  with
  | Some m -> Some m.Types.symbol
  | None   -> None

let print_moves moves =
  List.iter
    (fun move -> print_endline (move ^ " !!"))
    moves

let rec run_terminal (automaton : Types.automaton) mappings =
  match input_line stdin with
  | exception End_of_file ->
      print_endline "Bye!"
  | line ->
      let key = Parser.trim line in
      begin match translate_key mappings key with
      | None ->
          (* Touche inconnue : on ignore sans reset *)
          run_terminal automaton mappings
      | Some symbol ->
          let automaton' = Automaton.step automaton symbol in
          let moves = Automaton.get_moves automaton' in
          (* On affiche les moves si état final *)
          if moves <> [] then
            print_moves moves;
          (* On continue TOUJOURS depuis le nouvel état.
             Le reset est déjà géré dans Automaton.step :
             si aucune transition n'existe, step retourne Q0. *)
          run_terminal automaton' mappings
      end

let start automaton mappings =
  run_terminal automaton mappings