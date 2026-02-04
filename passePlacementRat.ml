open Tds
open Ast
open Type

type t1 = Ast.AstType.programme
type t2 = Ast.AstPlacement.programme




  let analyse_placement_expression e = e

  let rec analyse_placement_instruction base oia i =
    match i with
    | AstType.Declaration (ia, e) -> 
      let ne = analyse_placement_expression e in
      begin
        match info_ast_to_info ia with
        | InfoVar (_, t, _, _, _) ->
          modifier_adresse_variable base "LB" ia;
          (AstPlacement.Declaration (ia, ne), getTaille t)
        | _ -> failwith "Internal error"
      end
    | AstType.Affectation (ia, e) ->
      let ne = analyse_placement_expression e in
      (AstPlacement.Affectation (ia, ne), 0)
    | AstType.AffectationDeref (e1, e2) ->
      let ne1 = analyse_placement_expression e1 in
      let ne2 = analyse_placement_expression e2 in
      (AstPlacement.AffectationDeref (ne1, ne2), 0)
    | AstType.AffichageInt e ->
      let ne = analyse_placement_expression e in
      (AstPlacement.AffichageInt ne, 0)
    | AstType.AffichageRat e ->
      let ne = analyse_placement_expression e in
      (AstPlacement.AffichageRat ne, 0)
    | AstType.AffichageBool e ->
      let ne = analyse_placement_expression e in
      (AstPlacement.AffichageBool ne, 0)
    | AstType.AffichagePointeur e ->
      let ne = analyse_placement_expression e in
      (AstPlacement.AffichagePointeur ne, 0)
    | AstType.AffichageEnum e ->
      let ne = analyse_placement_expression e in
      (AstPlacement.AffichageEnum ne, 0)
    | AstType.Conditionnelle (e, bt, be) ->
      let ne = analyse_placement_expression e in
      let nbt = analyse_placement_bloc base oia bt in
      let nbe = analyse_placement_bloc base oia be in
      (AstPlacement.Conditionnelle (ne, nbt, nbe), 0)
    | AstType.TantQue (e, b) ->
      let ne = analyse_placement_expression e in
      let nb = analyse_placement_bloc base oia b in
      (AstPlacement.TantQue (ne, nb), 0)
    | AstType.Retour (e, info_fun) -> 
      let ne = analyse_placement_expression e in
      begin
        match info_ast_to_info info_fun with
        | InfoFun (_, tret, ltpam, _) ->
          let taille_params = List.fold_right (fun x y -> (getTaille x) + y) ltpam 0 in
          (AstPlacement.Retour (ne, getTaille tret, taille_params), 0)
        | _ -> failwith "Internal error"
      end
    | AstType.AppelProc (ia, le) ->
      let nle = List.map analyse_placement_expression le in
      (AstPlacement.AppelProc (ia, nle), 0)
    | AstType.RetourVide ia ->
      begin
        match info_ast_to_info ia with
        | InfoFun (_, _, ltpam, _) ->
          let taille_params = List.fold_right (fun x y -> (getTaille x) + y) ltpam 0 in
          (AstPlacement.RetourVide (ia, taille_params), 0)
        | _ -> failwith "Internal error"
      end
    | AstType.Empty -> (AstPlacement.Empty, 0)

  and analyse_placement_bloc base oia li =
    let rec placer_instructions deplacement instructions =
      match instructions with
      | [] -> ([], 0)
      | instr :: reste ->
        let (ni, taille) = analyse_placement_instruction (base + deplacement) oia instr in
        let (nreste, taille_reste) = placer_instructions (deplacement + taille) reste in
        (ni :: nreste, taille + taille_reste)
    in
    placer_instructions 0 li

  let analyse_placement_fonction (AstType.Fonction (info_fun, lp_info_ast, bl))=
    let refs_params = match info_ast_to_info info_fun with
      | InfoFun (_, _, _, refs) -> refs
      | _ -> failwith "Internal error"
    in
    
    let params_with_refs = List.combine lp_info_ast refs_params in
    let taille_totale_params = List.fold_left (fun acc (p, is_ref) ->
      match info_ast_to_info p with
      | InfoVar (_, t, _, _, _) -> acc + (if is_ref then 1 else getTaille t)
      | _ -> failwith "Internal error"
    ) 0 params_with_refs in
    
    let rec placer_parametres deplacement params_refs =
      match params_refs with
      | [] -> ()
      | (p, is_ref) :: reste ->
        begin
          match info_ast_to_info p with
          | InfoVar (_, t, _, _, _) ->
            let taille = if is_ref then 1 else getTaille t in
            modifier_adresse_variable deplacement "LB" p;
            placer_parametres (deplacement + taille) reste
          | _ -> failwith "Internal error"
        end
    in
    placer_parametres (-taille_totale_params) params_with_refs;
    let body = analyse_placement_bloc 3 (Some info_fun) bl in
    AstPlacement.Fonction (info_fun, lp_info_ast, body)

  let analyse_placement_enume (AstType.Enume(ia_enum, infos_valeurs)) =
    AstPlacement.Enume (ia_enum, infos_valeurs)

  let analyser (AstType.Programme (enumerations, fonctions, prog)) =
    let ne = List.map analyse_placement_enume enumerations in
    let nf = List.map analyse_placement_fonction fonctions in
    let nb = analyse_placement_bloc 0 None prog in
    let rec modifier_registre_bloc (li, taille) =
      match li with
      | [] -> ()
      | i :: reste ->
        begin
          match i with
          | AstPlacement.Declaration (info, _) ->
            begin
              match info_ast_to_info info with
              | InfoVar (_, _, d, _, _) -> modifier_adresse_variable d "SB" info
              | _ -> ()
            end
          | AstPlacement.AffectationDeref (_, _) -> ()
          | AstPlacement.AffichagePointeur _ -> ()
          | AstPlacement.AffichageEnum _ -> ()
          | AstPlacement.Conditionnelle (_, (bt, _), (be, _)) ->
            modifier_registre_bloc (bt, 0);
            modifier_registre_bloc (be, 0)
          | AstPlacement.TantQue (_, (b, _)) ->
            modifier_registre_bloc (b, 0)
          | _ -> ()
        end;
        modifier_registre_bloc (reste, taille)
    in
    modifier_registre_bloc nb;
    AstPlacement.Programme (ne, nf, nb)