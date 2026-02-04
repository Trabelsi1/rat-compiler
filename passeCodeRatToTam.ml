open Tds
open Ast
open Code
open Tam
open Type

type t1 = Ast.AstPlacement.programme
type t2 = string

(* analyser_expression : AstPlacement.expression -> string *)
(* Paramètre e : l'expression à analyser *)
(* Génère le code TAM pour évaluer l'expression et laisser le résultat sur la pile *)
let rec analyser_expression e =
  match e with
  | AstType.Booleen b ->
      if b then loadl_int 1 else loadl_int 0
  | AstType.Entier n ->
      loadl_int n
  | AstType.Binaire (b, e1, e2) ->
      let code1 = analyser_expression e1 in
      let code2 = analyser_expression e2 in
      begin
        match b with
        | AstType.Fraction ->
            code1 ^ code2  
        | AstType.PlusInt ->
            code1 ^ code2 ^ subr "IAdd"
        | AstType.PlusRat ->
            code1 ^ code2 ^ call "ST" "RAdd"
        | AstType.MultInt ->
            code1 ^ code2 ^ subr "IMul"
        | AstType.MultRat ->
            code1 ^ code2 ^ call "ST" "RMul"
        | AstType.EquInt ->
            code1 ^ code2 ^ subr "IEq"
        | AstType.EquBool ->
            code1 ^ code2 ^ subr "IEq"
        | AstType.EquEnum ->
            code1 ^ code2 ^ subr "IEq"
        | AstType.Inf ->
            code1 ^ code2 ^ subr "ILss"
      end
  | AstType.Unaire (u, e) ->
      let code_e = analyser_expression e in
      begin
        match u with
        | AstType.Numerateur ->
            code_e ^ pop 0 1  
        | AstType.Denominateur ->
            code_e ^ pop 1 1  
      end
  | AstType.Ident ia ->
      begin
        match info_ast_to_info ia with
        | InfoVar (_, t, dep, reg, is_ref) ->
            if is_ref then
              load 1 dep reg ^ loadi (getTaille t)
            else
              load (getTaille t) dep reg
        | InfoConst (_, v) ->
            loadl_int v
        | _ -> failwith "Internal error"
      end
  | AstType.Deref e ->
      let code_e = analyser_expression e in
      code_e ^ loadi 1
  | AstType.Adresse ia ->
      begin
        match info_ast_to_info ia with
        | InfoVar (_, _, dep, reg, _) ->
            loada dep reg
        | _ -> failwith "Internal error"
      end
  | AstType.Null ->
      subr "MNull"
  | AstType.New t ->
      push (getTaille t) ^ subr "MAlloc"
  | AstType.Ref ia ->
      begin
        match info_ast_to_info ia with
        | InfoVar (_, _, dep, reg, _) ->
            loada dep reg
        | _ -> failwith "Internal error"
      end
  | AstType.EnumValue ia ->
      begin
        match info_ast_to_info ia with
        | InfoEnumValue (_, _, position) ->
            loadl_int position
        | _ -> failwith "Internal error"
      end
  | AstType.AppelFonction (ia, le) ->
      let code_params = String.concat "" (List.map analyser_expression le) in
      begin
        match info_ast_to_info ia with
        | InfoFun (nom, _, _, _) ->
            code_params ^ call "ST" nom
        | _ -> failwith "Internal error"
      end


(* analyser_instruction : AstPlacement.instruction -> string *)
(* Paramètre i : l'instruction à analyser *)
(* Génère le code TAM pour exécuter l'instruction *)
let rec analyser_instruction i =
  match i with
  | AstPlacement.Declaration (ia, e) ->
      let code_e = analyser_expression e in
      begin
        match info_ast_to_info ia with
        | InfoVar (_, t, dep, reg, is_ref) ->
            if is_ref then
              code_e ^ load 1 dep reg ^ storei (getTaille t)
            else
              code_e ^ store (getTaille t) dep reg
        | _ -> failwith "Internal error"
      end
  | AstPlacement.Affectation (ia, e) ->
      let code_e = analyser_expression e in
      begin
        match info_ast_to_info ia with
        | InfoVar (_, t, dep, reg, is_ref) ->
            if is_ref then
              code_e ^ load 1 dep reg ^ storei (getTaille t)
            else
              code_e ^ store (getTaille t) dep reg
        | _ -> failwith "Internal error"
      end
  | AstPlacement.AffectationDeref (e1, e2) ->
      let code_e1 = analyser_expression e1 in
      let code_e2 = analyser_expression e2 in
      code_e2 ^ code_e1 ^ storei 1
  | AstPlacement.AffichageInt e ->
      analyser_expression e ^ subr "IOut"
  | AstPlacement.AffichagePointeur e ->
      analyser_expression e ^ subr "POut"
  | AstPlacement.AffichageRat e ->
      analyser_expression e ^ call "ST" "ROut"
  | AstPlacement.AffichageBool e ->
      analyser_expression e ^ subr "BOut"
  | AstPlacement.AffichageEnum e ->
      analyser_expression e ^ subr "BOut"
  | AstPlacement.Conditionnelle (c, (bt, _), (be, _)) ->
      let code_c = analyser_expression c in
      let code_bt = analyser_bloc bt in
      let code_be = analyser_bloc be in
      let etiq_else = getEtiquette () in
      let etiq_fin = getEtiquette () in
      code_c ^
      jumpif 0 etiq_else ^
      code_bt ^
      jump etiq_fin ^
      label etiq_else ^
      code_be ^
      label etiq_fin
  | AstPlacement.TantQue (c, (b, _)) ->
      let code_c = analyser_expression c in
      let code_b = analyser_bloc b in
      let etiq_debut = getEtiquette () in
      let etiq_fin = getEtiquette () in
      label etiq_debut ^
      code_c ^
      jumpif 0 etiq_fin ^
      code_b ^
      jump etiq_debut ^
      label etiq_fin
  | AstPlacement.Retour (e, taille_ret, taille_params) ->
      analyser_expression e ^
      return taille_ret taille_params
  | AstPlacement.AppelProc (ia, le) ->
      let code_params = String.concat "" (List.map analyser_expression le) in
      begin
        match info_ast_to_info ia with
        | InfoFun (nom, _, _, _) ->
            code_params ^ call "ST" nom
        | _ -> failwith "Internal error"
      end
  | AstPlacement.RetourVide (_, taille_params) ->
      return 0 taille_params
  | AstPlacement.Empty -> ""


(* analyser_bloc : AstPlacement.instruction list -> string *)
(* Paramètre li : liste d'instructions du bloc *)
(* Génère le code TAM pour exécuter le bloc *)
and analyser_bloc li =
  String.concat "" (List.map analyser_instruction li)


(* analyser_fonction : AstPlacement.fonction -> string *)
(* Paramètre : la fonction à analyser *)
(* Génère le code TAM pour la définition de la fonction *)
let analyser_fonction (AstPlacement.Fonction (ia, lp, (li, taille_bloc))) =
  match info_ast_to_info ia with
  | InfoFun (nom, typ_ret, _, _) ->
      let taille_params = List.fold_left (fun acc p ->
        match info_ast_to_info p with
        | InfoVar (_, t, _, _, _) -> acc + getTaille t
        | _ -> failwith "Internal error"
      ) 0 lp in
      label nom ^
      push taille_bloc ^
      analyser_bloc li ^
      (if typ_ret = Undefined then return 0 taille_params else "")
  | _ -> failwith "Internal error"


(* analyser : AstPlacement.programme -> string *)
(* Paramètre : le programme à analyser *)
(* Génère le code TAM complet pour le programme *)
let analyser (AstPlacement.Programme (_enumerations, fonctions, (prog, taille_prog))) =
  getEntete () ^
  String.concat "" (List.map analyser_fonction fonctions) ^
  label "main" ^
  push taille_prog ^
  analyser_bloc prog ^
  halt
