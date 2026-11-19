open Logic

(* Cel: dostępne nazwane założenia oraz formuła do udowodnienia *)
type goal = (string * formula) list * formula

(* Drzewo: potencjalnie niekompletne dowody, bez wyróżnionego celu *)
type tree =
  | Goal of goal
  | Done of theorem
  | ImpI of formula * tree
  | ImpE of tree * tree
  | BotE of formula * tree

(* Konteksty drzew *)
type ctx =
  | Top
  | InImpI of formula * ctx
  | InImpEL of ctx * tree
  | InImpER of tree * ctx
  | InBotE of formula * ctx

(* Dowód: kompletny dowód i dowód z aktywnym celem *)
type proof =
  | Complete of theorem
  | Active of goal * ctx

let rec plug t ctx =
  match ctx with
  | Top -> t
  | InImpI(f, c) -> plug (ImpI(f, t)) c
  | InImpEL(c, r) -> plug (ImpE(t, r)) c
  | InImpER(l, c) -> plug (ImpE(l, t)) c
  | InBotE(f, c) -> plug (BotE(f, t)) c

let rec go_down t ctx =
  match t with
  | Goal g -> Some (Active (g, ctx))
  | Done _ -> None
  | ImpI (f, t') -> go_down t' (InImpI (f, ctx))
  | BotE (f, t') -> go_down t' (InBotE (f, ctx))
  | ImpE (l, r) ->
    match go_down l (InImpEL (ctx, r)) with
    | Some pf -> Some pf
    | None -> go_down r (InImpER (l, ctx))

let rec go_up t ctx =
  match ctx with
  | Top -> None
  | InImpI (f, c) -> go_up (ImpI (f, t)) c
  | InBotE (f, c) -> go_up (BotE (f, t)) c
  | InImpER (l, c) -> go_up (ImpE (l, t)) c
  | InImpEL (c, r) ->
    match go_down r (InImpER (t, c)) with
    | Some pf -> Some pf
    | None -> go_up (ImpE (t, r)) c

let proof g f =
  Active((g, f), Top)

let qed pf =
  match pf with
  | Complete(thm) -> thm
  | Active(_) -> failwith "qed: dowód niekompletny"

let goal pf =
  match pf with
  | Complete(_) -> None
  | Active ((gamma, phi), _) -> Some(gamma, phi)

let next pf =
  match pf with
  | Complete(_) -> pf
  | Active(g, ctx) ->
    match go_up (Goal g) ctx with
    | Some pf' -> pf'
    | None ->
      match go_down (plug (Goal g) ctx) Top with
      | Some pf' -> pf'
      | None -> assert false

let intro name pf =
  match pf with
  | Active((gamma, Imp (psi, phi)), ctx) ->
    Active(((name, psi) :: gamma, phi), InImpI (psi, ctx))
  | Active(_) ->
    failwith "intro: cel nie jest implikacją"
  | Complete(_) ->
    failwith "intro: dowód jest już kompletny"

let apply _f _pf =
  (* TODO: zaimplementuj *)
  failwith "not implemented"

let apply_thm _thm _pf =
  (* TODO: zaimplementuj *)
  failwith "not implemented"

let apply_assm _name _pf =
  (* TODO: zaimplementuj *)
  failwith "not implemented"

let pp_print_proof fmtr pf =
  match goal pf with
  | None -> Format.pp_print_string fmtr "No more subgoals"
  | Some(g, f) ->
    Format.pp_open_vbox fmtr (-100);
    g |> List.iter (fun (name, f) ->
      Format.pp_print_cut fmtr ();
      Format.pp_open_hbox fmtr ();
      Format.pp_print_string fmtr name;
      Format.pp_print_string fmtr ":";
      Format.pp_print_space fmtr ();
      pp_print_formula fmtr f;
      Format.pp_close_box fmtr ());
    Format.pp_print_cut fmtr ();
    Format.pp_print_string fmtr (String.make 40 '=');
    Format.pp_print_cut fmtr ();
    pp_print_formula fmtr f;
    Format.pp_close_box fmtr ()
