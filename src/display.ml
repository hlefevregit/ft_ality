(* display.ml — Visualisation Tsdl de l'automate *)

(* -------------------------------------------------------------------
	 Helper : unwrap un Result Tsdl ou quitte proprement
	 Tsdl retourne des (Ok valeur) ou (Error msg) au lieu de lever
	 des exceptions — c'est plus fonctionnel mais demande ce helper.
	 ------------------------------------------------------------------- *)
let ok_or_exit = function
	| Ok x    -> x
	| Error (`Msg e) ->
			Printf.eprintf "SDL error: %s\n" e;
			exit 1

(* -------------------------------------------------------------------
	 Constantes visuelles
	 ------------------------------------------------------------------- *)
let screen_w    = 1280
let screen_h    = 800
let node_radius = 22
let level_gap   = 170
let node_gap    = 65
let side_panel_w = 320

(* -------------------------------------------------------------------
	 Mini rendu texte bitmap (5x7)
	 Permet d'afficher les labels de transitions sans SDL_ttf.
	 ------------------------------------------------------------------- *)

let char_bitmap c =
	match c with
	| 'A' -> ["01110"; "10001"; "10001"; "11111"; "10001"; "10001"; "10001"]
	| 'B' -> ["11110"; "10001"; "10001"; "11110"; "10001"; "10001"; "11110"]
	| 'C' -> ["01111"; "10000"; "10000"; "10000"; "10000"; "10000"; "01111"]
	| 'D' -> ["11110"; "10001"; "10001"; "10001"; "10001"; "10001"; "11110"]
	| 'E' -> ["11111"; "10000"; "10000"; "11110"; "10000"; "10000"; "11111"]
	| 'F' -> ["11111"; "10000"; "10000"; "11110"; "10000"; "10000"; "10000"]
	| 'G' -> ["01111"; "10000"; "10000"; "10111"; "10001"; "10001"; "01110"]
	| 'H' -> ["10001"; "10001"; "10001"; "11111"; "10001"; "10001"; "10001"]
	| 'I' -> ["11111"; "00100"; "00100"; "00100"; "00100"; "00100"; "11111"]
	| 'J' -> ["00001"; "00001"; "00001"; "00001"; "10001"; "10001"; "01110"]
	| 'K' -> ["10001"; "10010"; "10100"; "11000"; "10100"; "10010"; "10001"]
	| 'L' -> ["10000"; "10000"; "10000"; "10000"; "10000"; "10000"; "11111"]
	| 'M' -> ["10001"; "11011"; "10101"; "10101"; "10001"; "10001"; "10001"]
	| 'N' -> ["10001"; "11001"; "10101"; "10011"; "10001"; "10001"; "10001"]
	| 'O' -> ["01110"; "10001"; "10001"; "10001"; "10001"; "10001"; "01110"]
	| 'P' -> ["11110"; "10001"; "10001"; "11110"; "10000"; "10000"; "10000"]
	| 'Q' -> ["01110"; "10001"; "10001"; "10001"; "10101"; "10010"; "01101"]
	| 'R' -> ["11110"; "10001"; "10001"; "11110"; "10100"; "10010"; "10001"]
	| 'S' -> ["01111"; "10000"; "10000"; "01110"; "00001"; "00001"; "11110"]
	| 'T' -> ["11111"; "00100"; "00100"; "00100"; "00100"; "00100"; "00100"]
	| 'U' -> ["10001"; "10001"; "10001"; "10001"; "10001"; "10001"; "01110"]
	| 'V' -> ["10001"; "10001"; "10001"; "10001"; "10001"; "01010"; "00100"]
	| 'W' -> ["10001"; "10001"; "10001"; "10101"; "10101"; "10101"; "01010"]
	| 'X' -> ["10001"; "10001"; "01010"; "00100"; "01010"; "10001"; "10001"]
	| 'Y' -> ["10001"; "10001"; "01010"; "00100"; "00100"; "00100"; "00100"]
	| 'Z' -> ["11111"; "00001"; "00010"; "00100"; "01000"; "10000"; "11111"]
	| '[' -> ["01110"; "01000"; "01000"; "01000"; "01000"; "01000"; "01110"]
	| ']' -> ["01110"; "00010"; "00010"; "00010"; "00010"; "00010"; "01110"]
	| '_' -> ["00000"; "00000"; "00000"; "00000"; "00000"; "00000"; "11111"]
	| '-' -> ["00000"; "00000"; "00000"; "11111"; "00000"; "00000"; "00000"]
	| '/' -> ["00001"; "00010"; "00010"; "00100"; "01000"; "01000"; "10000"]
	| ':' -> ["00000"; "00100"; "00100"; "00000"; "00100"; "00100"; "00000"]
	| '>' -> ["10000"; "01000"; "00100"; "00010"; "00100"; "01000"; "10000"]
	| '0' -> ["01110"; "10001"; "10011"; "10101"; "11001"; "10001"; "01110"]
	| '1' -> ["00100"; "01100"; "00100"; "00100"; "00100"; "00100"; "01110"]
	| '2' -> ["01110"; "10001"; "00001"; "00010"; "00100"; "01000"; "11111"]
	| '3' -> ["11110"; "00001"; "00001"; "01110"; "00001"; "00001"; "11110"]
	| '4' -> ["00010"; "00110"; "01010"; "10010"; "11111"; "00010"; "00010"]
	| '5' -> ["11111"; "10000"; "10000"; "11110"; "00001"; "00001"; "11110"]
	| '6' -> ["01110"; "10000"; "10000"; "11110"; "10001"; "10001"; "01110"]
	| '7' -> ["11111"; "00001"; "00010"; "00100"; "01000"; "01000"; "01000"]
	| '8' -> ["01110"; "10001"; "10001"; "01110"; "10001"; "10001"; "01110"]
	| '9' -> ["01110"; "10001"; "10001"; "01111"; "00001"; "00001"; "01110"]
	| ' ' -> ["00000"; "00000"; "00000"; "00000"; "00000"; "00000"; "00000"]
	| _   -> ["00000"; "01110"; "00010"; "00100"; "00100"; "00000"; "00100"]

let draw_filled_rect renderer x y w h =
	let rect = Tsdl.Sdl.Rect.create ~x ~y ~w ~h in
	ok_or_exit (Tsdl.Sdl.render_fill_rect renderer (Some rect))

let draw_char renderer x y scale ch =
	let bmp = char_bitmap ch in
	List.iteri
		(fun row bits ->
			String.iteri
				(fun col bit ->
					if bit = '1' then
						draw_filled_rect renderer
							(x + col * scale) (y + row * scale)
							scale scale)
				bits)
		bmp

let draw_text renderer x y scale text =
	String.iteri
		(fun i ch -> draw_char renderer (x + i * (6 * scale)) y scale ch)
		text

let draw_transition_label renderer x1 y1 x2 y2 raw_label =
	let label = String.uppercase_ascii raw_label in
	let text_scale = 2 in
	let text_w = String.length label * 6 * text_scale in
	let text_h = 7 * text_scale in
	let mx = (x1 + x2) / 2 in
	let my = (y1 + y2) / 2 in
	let dx = float_of_int (x2 - x1) in
	let dy = float_of_int (y2 - y1) in
	let len = sqrt (dx *. dx +. dy *. dy) in
	let (offx, offy) =
		if len < 1.0 then (0, 0)
		else
			let nx = -.dy /. len in
			let ny = dx /. len in
			(int_of_float (nx *. 14.0), int_of_float (ny *. 14.0))
	in
	let tx = mx + offx - (text_w / 2) in
	let ty = my + offy - (text_h / 2) in
	(* fond du label pour rester lisible au-dessus des flèches *)
	ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer 20 20 30 255);
	draw_filled_rect renderer (tx - 3) (ty - 2) (text_w + 6) (text_h + 4);
	(* texte *)
	ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer 240 240 240 255);
	draw_text renderer tx ty text_scale label

let label_from_binding (mappings : Types.mapping list) (symbol : string) =
	let keys =
		List.fold_left
			(fun acc (m : Types.mapping) ->
				if m.symbol = symbol then m.key :: acc else acc)
			[]
			mappings
	in
	match List.rev keys with
	| [] -> symbol
	| [one] -> one
	| many -> String.concat "/" many

let draw_mappings_panel renderer (mappings : Types.mapping list) =
	let panel_x = screen_w - side_panel_w in
	(* fond du panneau latéral *)
	ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer 18 18 32 255);
	draw_filled_rect renderer panel_x 0 side_panel_w screen_h;
	(* séparateur vertical *)
	ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer 60 60 90 255);
	draw_filled_rect renderer panel_x 0 2 screen_h;

	(* titre *)
	ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer 230 230 255 255);
	draw_text renderer (panel_x + 16) 18 2 "MAPPINGS";

	(* contenu *)
	let max_rows = (screen_h - 70) / 20 in
	let rec draw_rows i rows =
		match rows with
		| [] -> ()
		| _ when i >= max_rows ->
			ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer 190 190 210 255);
			draw_text renderer (panel_x + 16) (screen_h - 24) 1 "..."
		| (m : Types.mapping) :: rest ->
			let line =
				(String.uppercase_ascii m.key)
				^ " -> "
				^ (String.uppercase_ascii m.symbol)
			in
			ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer 210 210 230 255);
			draw_text renderer (panel_x + 16) (54 + i * 20) 1 line;
			draw_rows (i + 1) rest
	in
	draw_rows 0 mappings

(* -------------------------------------------------------------------
	 Initialisation SDL — retourne (window, renderer)
	 ------------------------------------------------------------------- *)
let init () =
	ok_or_exit (Tsdl.Sdl.init Tsdl.Sdl.Init.video);
	let window = ok_or_exit (Tsdl.Sdl.create_window
		"ft_ality  automaton visualizer"
		~x:Tsdl.Sdl.Window.pos_centered
		~y:Tsdl.Sdl.Window.pos_centered
		~w:screen_w ~h:screen_h
		Tsdl.Sdl.Window.shown) in
	let renderer = ok_or_exit (Tsdl.Sdl.create_renderer window
		~flags:Tsdl.Sdl.Renderer.accelerated) in
	(window, renderer)

(* -------------------------------------------------------------------
	 Layout BFS : calcule le niveau (colonne) de chaque état
	 ------------------------------------------------------------------- *)
let compute_levels (automaton : Types.automaton) =
	let levels = Hashtbl.create 64 in
	Hashtbl.add levels 0 0;
	let queue = Queue.create () in
	Queue.add 0 queue;
	let rec bfs () =
		if Queue.is_empty queue then ()
		else
			let state = Queue.pop queue in
			let level = Hashtbl.find levels state in
			List.iter
				(fun (src, _, dst) ->
					if src = state && not (Hashtbl.mem levels dst) then begin
						Hashtbl.add levels dst (level + 1);
						Queue.add dst queue
					end)
				automaton.Types.transitions;
			bfs ()
	in
	bfs ();
	levels

(* Calcule les positions (x, y) de chaque état *)
let compute_positions (automaton : Types.automaton) =
	let levels = compute_levels automaton in
	let by_level = Hashtbl.create 16 in
	Hashtbl.iter
		(fun state level ->
			let lst = try Hashtbl.find by_level level with Not_found -> [] in
			Hashtbl.replace by_level level (state :: lst))
		levels;
	let positions = Hashtbl.create 64 in
	Hashtbl.iter
		(fun level states ->
			let sorted = List.sort compare states in
			let n = List.length sorted in
			let x = 60 + level * level_gap in
			let start_y = screen_h / 2 - (n - 1) * node_gap / 2 in
			List.iteri
				(fun i state ->
					let y = start_y + i * node_gap in
					Hashtbl.add positions state (x, y))
				sorted)
		by_level;
	positions

(* -------------------------------------------------------------------
	 Primitives de dessin avec Tsdl
	 ------------------------------------------------------------------- *)

let set_color r renderer (rr, gg, bb) =
	ignore r;
	ok_or_exit (Tsdl.Sdl.set_render_draw_color renderer rr gg bb 255)

(* Cercle plein par scanlines horizontales *)
let fill_circle renderer cx cy radius =
	for dy = -radius to radius do
		let dx = int_of_float
			(sqrt (float_of_int (radius * radius - dy * dy))) in
		ok_or_exit (Tsdl.Sdl.render_draw_line renderer
			(cx - dx) (cy + dy) (cx + dx) (cy + dy))
	done

(* Contour de cercle *)
let draw_circle_outline renderer cx cy radius =
	let n = 64 in
	for i = 0 to n - 1 do
		let a1 = 2.0 *. Float.pi *. float_of_int i       /. float_of_int n in
		let a2 = 2.0 *. Float.pi *. float_of_int (i + 1) /. float_of_int n in
		let x1 = cx + int_of_float (float_of_int radius *. cos a1) in
		let y1 = cy + int_of_float (float_of_int radius *. sin a1) in
		let x2 = cx + int_of_float (float_of_int radius *. cos a2) in
		let y2 = cy + int_of_float (float_of_int radius *. sin a2) in
		ok_or_exit (Tsdl.Sdl.render_draw_line renderer x1 y1 x2 y2)
	done

(* Flèche entre deux noeuds — s'arrête au bord des cercles *)
let draw_arrow renderer x1 y1 x2 y2 =
	let dx = float_of_int (x2 - x1) in
	let dy = float_of_int (y2 - y1) in
	let len = sqrt (dx *. dx +. dy *. dy) in
	if len < 1.0 then ()
	else begin
		let ux = dx /. len and uy = dy /. len in
		let r = float_of_int node_radius in
		(* Points de départ et d'arrivée sur le bord des cercles *)
		let sx = x1 + int_of_float (ux *. (r +. 2.0)) in
		let sy = y1 + int_of_float (uy *. (r +. 2.0)) in
		let ex = x2 - int_of_float (ux *. (r +. 4.0)) in
		let ey = y2 - int_of_float (uy *. (r +. 4.0)) in
		ok_or_exit (Tsdl.Sdl.render_draw_line renderer sx sy ex ey);
		(* Tête de flèche *)
		let angle = 0.4 in
		let alen = 10.0 in
		let ax1 = ex - int_of_float (alen *. (ux *. cos angle -. uy *. sin angle)) in
		let ay1 = ey - int_of_float (alen *. (uy *. cos angle +. ux *. sin angle)) in
		let ax2 = ex - int_of_float (alen *. (ux *. cos angle +. uy *. sin angle)) in
		let ay2 = ey - int_of_float (alen *. (uy *. cos angle -. ux *. sin angle)) in
		ok_or_exit (Tsdl.Sdl.render_draw_line renderer ex ey ax1 ay1);
		ok_or_exit (Tsdl.Sdl.render_draw_line renderer ex ey ax2 ay2)
	end

(* -------------------------------------------------------------------
	 Rendu complet d'une frame
	 ------------------------------------------------------------------- *)
let draw renderer (automaton : Types.automaton) positions mappings =
	(* Fond noir *)
	set_color renderer renderer (10, 10, 20);
	ok_or_exit (Tsdl.Sdl.render_clear renderer);

	(* Arêtes *)
	List.iter
		(fun (src, sym, dst) ->
			match Hashtbl.find_opt positions src,
						Hashtbl.find_opt positions dst with
			| Some (x1, y1), Some (x2, y2) ->
					let is_active = src = automaton.Types.current in
					let label = label_from_binding mappings sym in
					if is_active then
						set_color renderer renderer (80, 220, 100)  (* vert si actif *)
					else
						set_color renderer renderer (70, 70, 100);  (* gris sinon *)
					draw_arrow renderer x1 y1 x2 y2;
					draw_transition_label renderer x1 y1 x2 y2 label
			| _ -> ())
		automaton.Types.transitions;

	(* Noeuds *)
	Hashtbl.iter
		(fun state (x, y) ->
			let is_final  = List.mem_assoc state automaton.Types.finals in
			let is_active = state = automaton.Types.current in
			(* Remplissage *)
			let fill_col =
				if is_active     then (60, 200, 80)   (* vert — état courant *)
				else if is_final then (180, 60, 60)   (* rouge — état final *)
				else                  (50, 70, 140)   (* bleu — état normal *)
			in
			set_color renderer renderer fill_col;
			fill_circle renderer x y node_radius;
			(* Contour blanc *)
			set_color renderer renderer (200, 200, 200);
			draw_circle_outline renderer x y node_radius)
		positions;

	(* Panneau de légende des touches/symboles *)
	draw_mappings_panel renderer mappings;

	Tsdl.Sdl.render_present renderer

(* -------------------------------------------------------------------
	 Lecture des events clavier
	 ------------------------------------------------------------------- *)
let event = Tsdl.Sdl.Event.create ()

type key_event = Key of string | Timeout

let ticks () = Int32.to_int (Tsdl.Sdl.get_ticks ())

(* Returns an absolute deadline `ms` milliseconds from now. *)
let make_deadline ms = ticks () + ms

(* Waits for a Key_down event until the absolute deadline.
   Non-keyboard SDL events (mouse, resize, …) loop without resetting the
   deadline, so only a real key press can extend the timer. *)
let rec wait_until_deadline deadline =
	let remaining = deadline - ticks () in
	if remaining <= 0 then Timeout
	else if not (Tsdl.Sdl.wait_event_timeout (Some event) remaining) then Timeout
	else
		begin match Tsdl.Sdl.Event.(enum (get event typ)) with
		| `Key_down ->
				let scancode = Tsdl.Sdl.Event.(get event keyboard_scancode) in
				let name = Tsdl.Sdl.get_scancode_name scancode in
				Key (String.lowercase_ascii name)
		| `Quit ->
				Tsdl.Sdl.quit ();
				exit 0
		| _ ->
				wait_until_deadline deadline  (* remaining time shrinks naturally *)
		end