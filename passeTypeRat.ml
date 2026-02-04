(* Module de la passe de gestion des identifiants *)
(* doit être conforme à l'interface Passe *)
open Tds
open Exceptions
open Ast
open Type

type t1 = Ast.AstTds.programme
type t2 = Ast.AstType.programme


(* analyse_type_expression : AstTds.expression -> typ * AstType.expression *)
(* Paramètre e : l'expression à analyser *)
(* Vérifie le bon typage et transforme l'expression en une expression de type AstType.expression *)
(* Renvoie le type de l'expression et l'expression transformée *)
(* Erreur si mauvais typage *)
let rec analyse_type_expression e = 
  match e with 
  | AstTds.AppelFonction (ia, le) ->
      begin
        match info_ast_to_info ia with
        | InfoFun (nom, tret, tparams, refs_params) ->
          let nle = List.map analyse_type_expression le in
          let tparam_reels = List.map fst nle in
          let refs_reels = List.map (fun e -> match e with AstTds.Ref _ -> true | _ -> false) le in
          if List.length refs_reels <> List.length refs_params then
            raise (TypesParametresInattendus (tparam_reels, tparams))
          else
            begin
              let rec check_refs i expected actual =
                match (expected, actual) with
                | ([], []) -> ()
                | (e::et, a::at) ->
                  if e <> a then raise (RefMismatch (nom, i + 1))
                  else check_refs (i+1) et at
                | _ -> failwith "Erreur interne: longueurs differentes"
              in
              check_refs 0 refs_params refs_reels;
              let tparam_reels_corriges = List.map2 (fun (t, _) is_ref ->
                if is_ref then
                  match t with
                  | Pointeur pt -> pt
                  | _ -> t
                else t
              ) nle refs_reels in
              if est_compatible_list tparam_reels_corriges tparams then
                (tret, AstType.AppelFonction (ia, List.map snd nle))
              else
                raise (TypesParametresInattendus (tparam_reels_corriges, tparams))
            end
        | _ -> failwith "Erreur interne"
      end

  | AstTds.Ident ia ->
    begin
        match info_ast_to_info ia with
        | InfoVar (_, t, _, _, _) -> (t, AstType.Ident ia)
        | InfoConst (_, v) -> (Int, AstType.Entier v)
        | _ -> failwith "Erreur interne"
    end

  | AstTds.Booleen b -> (Bool, AstType.Booleen b)

  | AstTds.Entier n -> (Int, AstType.Entier n)

  | AstTds.Unaire (u, exp) ->
      let (te, ne) = analyse_type_expression exp in
      begin
        match u with
        | AstSyntax.Numerateur ->
          if est_compatible te Rat then
            (Int, AstType.Unaire (AstType.Numerateur, ne))
          else
            raise (TypeInattendu (te, Rat))
        | AstSyntax.Denominateur ->
          if est_compatible te Rat then
            (Int, AstType.Unaire (AstType.Denominateur, ne))
          else
            raise (TypeInattendu (te, Rat))
      end

  | AstTds.Binaire (b, exp1, exp2) ->
      let (t1, ne1) = analyse_type_expression exp1 in
      let (t2, ne2) = analyse_type_expression exp2 in
      begin
        match b with
        | AstSyntax.Fraction ->
          if est_compatible t1 Int && est_compatible t2 Int then
            (Rat, AstType.Binaire (AstType.Fraction, ne1, ne2))
          else
            raise (TypeBinaireInattendu (b, t1, t2))
        | AstSyntax.Plus ->
          if est_compatible t1 Int && est_compatible t2 Int then
            (Int, AstType.Binaire (AstType.PlusInt, ne1, ne2))
          else if est_compatible t1 Rat && est_compatible t2 Rat then
            (Rat, AstType.Binaire (AstType.PlusRat, ne1, ne2))
          else
            raise (TypeBinaireInattendu (b, t1, t2))
        | AstSyntax.Mult ->
          if est_compatible t1 Int && est_compatible t2 Int then
            (Int, AstType.Binaire (AstType.MultInt, ne1, ne2))
          else if est_compatible t1 Rat && est_compatible t2 Rat then
            (Rat, AstType.Binaire (AstType.MultRat, ne1, ne2))
          else
            raise (TypeBinaireInattendu (b, t1, t2))
        | AstSyntax.Equ ->
          if est_compatible t1 Int && est_compatible t2 Int then
            (Bool, AstType.Binaire (AstType.EquInt, ne1, ne2))
          else if est_compatible t1 Bool && est_compatible t2 Bool then
            (Bool, AstType.Binaire (AstType.EquBool, ne1, ne2))
          else
            begin
              (* Vérifier si les deux sont des enums du même type *)
              match (t1, t2) with
              | (Enum nom_enum1, Enum nom_enum2) when nom_enum1 = nom_enum2 ->
                (Bool, AstType.Binaire (AstType.EquEnum, ne1, ne2))
              | _ -> raise (TypeBinaireInattendu (b, t1, t2))
            end
        | AstSyntax.Inf ->
          if est_compatible t1 Int && est_compatible t2 Int then
            (Bool, AstType.Binaire (AstType.Inf, ne1, ne2))
          else
            raise (TypeBinaireInattendu (b, t1, t2))
      end

  | AstTds.Deref exp ->
      let (te, ne) = analyse_type_expression exp in
      begin
        match te with
        | Pointeur pt -> (pt, AstType.Deref ne)
        | _ -> raise (TypeInattendu (te, Pointeur Undefined))
      end
  
  | AstTds.Adresse ia ->
      begin
        match info_ast_to_info ia with
        | InfoVar (_, t, _, _, _) -> (Pointeur t, AstType.Adresse ia)
        | _ -> failwith "Erreur interne"
      end
  
  | AstTds.Null -> (Pointeur Undefined, AstType.Null)
  
  | AstTds.New t -> (Pointeur t, AstType.New t)
  
  | AstTds.Ref ia ->
      begin
        match info_ast_to_info ia with
        | InfoVar (_, t, _, _, _) -> (Pointeur t, AstType.Ref ia)
        | _ -> failwith "Erreur interne"
      end
  
  | AstTds.EnumValue ia ->
      begin
        match info_ast_to_info ia with
        | InfoEnumValue (_, nom_enum, _) -> (Enum nom_enum, AstType.EnumValue ia)
        | _ -> failwith "Erreur interne"
      end


(* analyse_type_instruction : info_ast option -> AstTds.instruction -> AstType.instruction *)
(* Paramètre oia : None si l'instruction i est dans le bloc principal,
                   Some ia où ia est l'information associée à la fonction dans laquelle est l'instruction i sinon *)
(* Paramètre i : l'instruction à analyser *)
(* Vérifie le bon typage et transforme l'instruction en une instruction de type AstType.instruction *)
(* Erreur si mauvais typage *)
let rec analyse_type_instruction oia i =
  match i with
  | AstTds.Declaration (t, ia, e) ->
      let (te, ne) = analyse_type_expression e in
      if est_compatible te t then
        begin
          modifier_type_variable t ia;
          AstType.Declaration (ia, ne)
        end
      else
        raise (TypeInattendu (te, t))

  | AstTds.Affectation (ia, e) ->
      let (te, ne) = analyse_type_expression e in
      begin
        match info_ast_to_info ia with
        | InfoVar (_, t, _, _, _) ->
          if est_compatible te t then
            AstType.Affectation (ia, ne)
          else
            raise (TypeInattendu (te, t))
        | _ -> failwith "Erreur interne"
      end

  | AstTds.AffectationDeref (e1, e2) ->
      let (t1, ne1) = analyse_type_expression e1 in
      let (t2, ne2) = analyse_type_expression e2 in
      begin
        match t1 with
        | Pointeur pt ->
          if est_compatible t2 pt then
            AstType.AffectationDeref (ne1, ne2)
          else
            raise (TypeInattendu (t2, pt))
        | _ -> raise (TypeInattendu (t1, Pointeur Undefined))
      end

  | AstTds.Empty -> AstType.Empty

  | AstTds.Affichage e ->
      let (te, ne) = analyse_type_expression e in
      begin
        match te with
        | Int -> AstType.AffichageInt ne
        | Rat -> AstType.AffichageRat ne
        | Bool -> AstType.AffichageBool ne
        | Pointeur _ -> AstType.AffichagePointeur ne
        | Enum _ -> AstType.AffichageEnum ne
        | Void -> failwith "Erreur interne: affichage d'une valeur void"
        | Undefined -> failwith "Erreur interne"
      end

  | AstTds.Conditionnelle (c, t, e) ->
      let (tc, nc) = analyse_type_expression c in
      if est_compatible tc Bool then
        begin
          let tast = analyse_type_bloc oia t in
          let east = analyse_type_bloc oia e in
          AstType.Conditionnelle (nc, tast, east)
        end
      else
        raise (TypeInattendu (tc, Bool))

  | AstTds.TantQue (c, b) ->
      let (tc, nc) = analyse_type_expression c in
      if est_compatible tc Bool then
        begin
          let bast = analyse_type_bloc oia b in
          AstType.TantQue (nc, bast)
        end
      else
        raise (TypeInattendu (tc, Bool))

  | AstTds.Retour (e, ia) ->
      begin
        match oia with
        | None -> raise RetourDansMain
        | Some info_fun ->
          let (te, ne) = analyse_type_expression e in
          begin
            match info_ast_to_info info_fun with
            | InfoFun (_, tret, _, _) ->
              if est_compatible te tret then
                AstType.Retour (ne, ia)
              else
                raise (TypeInattendu (te, tret))
            | _ -> failwith "Erreur interne"
          end
      end


  | AstTds.AppelProc (ia, le) ->
      begin
        match info_ast_to_info ia with
        | InfoFun (nom, tret, tparams, refs_params) ->
          if tret <> Void then
            raise (TypeInattendu (tret, Void));
          let nle = List.map analyse_type_expression le in
          let tparam_reels = List.map fst nle in
          let refs_reels = List.map (fun e -> match e with AstTds.Ref _ -> true | _ -> false) le in
          if List.length refs_reels <> List.length refs_params then
            raise (TypesParametresInattendus (tparam_reels, tparams))
          else
            begin
              let rec check_refs i expected actual =
                match (expected, actual) with
                | ([], []) -> ()
                | (e::et, a::at) ->
                  if e <> a then raise (RefMismatch (nom, i + 1))
                  else check_refs (i+1) et at
                | _ -> failwith "Erreur interne: longueurs differentes"
              in
              check_refs 0 refs_params refs_reels;
              let tparam_reels_corriges = List.map2 (fun (t, _) is_ref ->
                if is_ref then
                  match t with
                  | Pointeur pt -> pt
                  | _ -> t
                else t
              ) nle refs_reels in
              if est_compatible_list tparam_reels_corriges tparams then
                AstType.AppelProc (ia, List.map snd nle)
              else
                raise (TypesParametresInattendus (tparam_reels_corriges, tparams))
            end
        | _ -> failwith "Erreur interne"
      end
  
  | AstTds.RetourVide ia ->
      begin
        match oia with
        | None -> raise RetourDansMain
        | Some info_fun ->
          begin
            match info_ast_to_info info_fun with
            | InfoFun (_, tret, _, _) ->
              if tret <> Void then
                raise (TypeInattendu (Void, tret));
              AstType.RetourVide ia
            | _ -> failwith "Erreur interne"
          end
      end


(* analyse_type_bloc : info_ast option -> AstTds.bloc -> AstType.bloc *)
(* Paramètre oia : None si le bloc li est dans le programme principal,
                   Some ia où ia est l'information associée à la fonction dans laquelle est le bloc li sinon *)
(* Paramètre li : liste d'instructions à analyser *)
(* Vérifie le bon typage et transforme le bloc en un bloc de type AstType.bloc *)
(* Erreur si mauvais typage *)
and analyse_type_bloc oia li =
  let nli = List.map (analyse_type_instruction oia) li in
  nli


(* analyse_type_fonction : AstTds.fonction -> AstType.fonction *)
(* Paramètre : la fonction à analyser *)
(* Vérifie le bon typage et transforme la fonction en une fonction de type AstType.fonction *)
(* Erreur si mauvais typage *)
let analyse_type_fonction (AstTds.Fonction(_, info_fun, lp, li)) =
  List.iter (fun (_, tparam, ia) ->
    modifier_type_variable tparam ia
  ) lp;
  let lp_info_ast = List.map (fun (_,_,ia) -> ia) lp in
  let body = analyse_type_bloc (Some info_fun) li in
    begin
    match info_ast_to_info info_fun with
    | InfoFun (nom, typ_ret, _, _) ->
        if typ_ret <> Undefined then begin
          let rec contient_return instructions =
            List.exists (fun instr ->
              match instr with
              | AstType.Retour _ -> true
              | AstType.RetourVide _ -> true
              | AstType.Conditionnelle (_, b1, b2) ->
                  contient_return b1 || contient_return b2
              | AstType.TantQue (_, b) -> contient_return b
              | _ -> false
            ) instructions
          in
          if not (contient_return body) then
            raise (RetourManquant nom)
        end
    | _ -> failwith "Internal error"
  end;
  
  AstType.Fonction (info_fun, lp_info_ast, body)


(* analyse_type_enume : AstTds.enume -> AstType.enume *)
(* Paramètre : l'énumération à analyser *)
(* Transforme l'énumération en une énumération de type AstType.enume *)
(* Pas de vérification de type nécessaire pour les enums *)
let analyse_type_enume (AstTds.Enume(ia_enum, infos_valeurs)) =
  AstType.Enume (ia_enum, infos_valeurs)



(* analyser : AstTds.programme -> AstType.programme *)
(* Paramètre : le programme à analyser *)
(* Vérifie le bon typage et transforme le programme en un programme de type AstType.programme *)
(* Erreur si mauvais typage *)
let analyser (AstTds.Programme (enumerations, fonctions, prog)) =
  let ne = List.map analyse_type_enume enumerations in
  let nf = List.map analyse_type_fonction fonctions in
  let nb = analyse_type_bloc None prog in
  AstType.Programme (ne, nf, nb)
