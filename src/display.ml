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

(* -------------------------------------------------------------------
	 Initialisation SDL — retourne (window, renderer)
	 ------------------------------------------------------------------- *)
let init () =
	ok_or_exit (Tsdl.Sdl.init Tsdl.Sdl.Init.video);
	let window = ok_or_exit (Tsdl.Sdl.create_window
		"ft_ality — automaton visualizer"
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
let draw renderer (automaton : Types.automaton) positions =
	(* Fond noir *)
	set_color renderer renderer (10, 10, 20);
	ok_or_exit (Tsdl.Sdl.render_clear renderer);

	(* Arêtes *)
	List.iter
		(fun (src, _sym, dst) ->
			match Hashtbl.find_opt positions src,
						Hashtbl.find_opt positions dst with
			| Some (x1, y1), Some (x2, y2) ->
					let is_active = src = automaton.Types.current in
					if is_active then
						set_color renderer renderer (80, 220, 100)  (* vert si actif *)
					else
						set_color renderer renderer (70, 70, 100);  (* gris sinon *)
					draw_arrow renderer x1 y1 x2 y2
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

	Tsdl.Sdl.render_present renderer

(* -------------------------------------------------------------------
	 Lecture des events clavier
	 ------------------------------------------------------------------- *)
let event = Tsdl.Sdl.Event.create ()

let rec wait_key () =
	match Tsdl.Sdl.wait_event (Some event) with
	| Error _ -> wait_key ()
	| Ok () ->
		begin match Tsdl.Sdl.Event.(enum (get event typ)) with
		| `Key_down ->
				let scancode = Tsdl.Sdl.Event.(get event keyboard_scancode) in
				let name = Tsdl.Sdl.get_scancode_name scancode in
				String.lowercase_ascii name
		| `Quit ->
				Tsdl.Sdl.quit ();
				exit 0
		| _ ->
				wait_key ()
		end