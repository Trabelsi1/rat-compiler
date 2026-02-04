(* Module de la passe de gestion des identifiants *)
(* doit être conforme à l'interface Passe *)
open Tds
open Exceptions
open Ast

type t1 = Ast.AstSyntax.programme
type t2 = Ast.AstTds.programme

(* analyse_tds_expression : tds -> AstSyntax.expression -> AstTds.expression *)
(* Paramètre tds : la table des symboles courante *)
(* Paramètre e : l'expression à analyser *)
(* Vérifie la bonne utilisation des identifiants et tranforme l'expression
en une expression de type AstTds.expression *)
(* Erreur si mauvaise utilisation des identifiants *)
let rec analyse_tds_expression tds e = 
  match e with 
  | AstSyntax.AppelFonction (s, l) ->
      begin
        match chercherGlobalement tds s with
        | None -> raise (IdentifiantNonDeclare s)
        | Some ia ->
          begin
            match info_ast_to_info ia with
            | InfoFun _ ->
              let l_ast = List.map (analyse_tds_expression tds) l in
              AstTds.AppelFonction (ia, l_ast)
            | _ -> raise (MauvaiseUtilisationIdentifiant s)
          end
      end
  | AstSyntax.Ident s ->
    begin
        match chercherGlobalement tds s with
        | None ->
          raise (IdentifiantNonDeclare s)
        | Some ia ->
          begin
            match info_ast_to_info ia with
            | InfoFun _ -> raise (MauvaiseUtilisationIdentifiant s)
            | _ -> AstTds.Ident ia
          end
    end
  | AstSyntax.Booleen b -> AstTds.Booleen b

  | AstSyntax.Entier n -> AstTds.Entier n

  | AstSyntax.Unaire (u, exp) -> AstTds.Unaire(u, analyse_tds_expression tds exp)

  | AstSyntax.Binaire (b, exp1, exp2) -> let ne1 = analyse_tds_expression tds exp1 in
                                        let ne2 = analyse_tds_expression tds exp2 in
                                      AstTds.Binaire (b, ne1, ne2)
  
  | AstSyntax.Deref exp ->
      let ne = analyse_tds_expression tds exp in
      AstTds.Deref ne
  
  | AstSyntax.Adresse n ->
    begin
        match chercherGlobalement tds n with
        | None -> raise (IdentifiantNonDeclare n)
        | Some ia ->
          begin
            match info_ast_to_info ia with
            | InfoVar _ -> AstTds.Adresse ia
            | _ -> raise (MauvaiseUtilisationIdentifiant n)
          end
    end
  
  | AstSyntax.Null -> AstTds.Null
  
  | AstSyntax.New t -> AstTds.New t
  
  | AstSyntax.Ref n ->
    begin
      match chercherGlobalement tds n with
      | None -> raise (IdentifiantNonDeclare n)
      | Some info ->
        match info_ast_to_info info with
        | InfoVar _ -> AstTds.Ref info
        | _ -> raise (MauvaiseUtilisationIdentifiant n)
    end
  
  | AstSyntax.EnumValue n ->
    begin
      match chercherGlobalement tds n with
      | None -> raise (IdentifiantNonDeclare n)
      | Some info ->
        match info_ast_to_info info with
        | InfoEnumValue _ -> AstTds.EnumValue info
        | _ -> raise (MauvaiseUtilisationIdentifiant n)
    end


(* analyse_tds_instruction : tds -> info_ast option -> AstSyntax.instruction -> AstTds.instruction *)
(* Paramètre tds : la table des symboles courante *)
(* Paramètre oia : None si l'instruction i est dans le bloc principal,
                   Some ia où ia est l'information associée à la fonction dans laquelle est l'instruction i sinon *)
(* Paramètre i : l'instruction à analyser *)
(* Vérifie la bonne utilisation des identifiants et tranforme l'instruction
en une instruction de type AstTds.instruction *)
(* Erreur si mauvaise utilisation des identifiants *)
let rec analyse_tds_instruction tds oia i =
  match i with
  | AstSyntax.Declaration (t, n, e) ->
      begin
        match chercherLocalement tds n with
        | None ->
            let ne = analyse_tds_expression tds e in
            let info = InfoVar (n,Undefined, 0, "", false) in
            let ia = info_to_info_ast info in
            ajouter tds n ia;
            AstTds.Declaration (t, ia, ne)
        | Some _ ->
            raise (DoubleDeclaration n)
      end
  | AstSyntax.Affectation (n,e) ->
      begin
        match chercherGlobalement tds n with
        | None ->
          raise (IdentifiantNonDeclare n)
        | Some info ->
          begin
            match info_ast_to_info info with
            | InfoVar _ ->
              let ne = analyse_tds_expression tds e in
              AstTds.Affectation (info, ne)
            |  _ ->
              raise (MauvaiseUtilisationIdentifiant n)
          end
      end
  | AstSyntax.AffectationDeref (e1, e2) ->
      let ne1 = analyse_tds_expression tds e1 in
      let ne2 = analyse_tds_expression tds e2 in
      AstTds.AffectationDeref (ne1, ne2)
  | AstSyntax.Constante (n,v) ->
      begin
        match chercherLocalement tds n with
        | None ->
          ajouter tds n (info_to_info_ast (InfoConst (n,v)));
          AstTds.Empty
        | Some _ ->
          raise (DoubleDeclaration n)
      end
  | AstSyntax.Affichage e ->
      let ne = analyse_tds_expression tds e in
      AstTds.Affichage (ne)

  | AstSyntax.Conditionnelle (c,t,e) ->
      let nc = analyse_tds_expression tds c in
      let tast = analyse_tds_bloc tds oia t in
      let east = analyse_tds_bloc tds oia e in
      AstTds.Conditionnelle (nc, tast, east)

  | AstSyntax.TantQue (c,b) ->
      let nc = analyse_tds_expression tds c in
      let bast = analyse_tds_bloc tds oia b in
      AstTds.TantQue (nc, bast)

  | AstSyntax.Retour (e) ->
      begin
      match oia with
      | None -> raise RetourDansMain
      | Some ia ->
        let ne = analyse_tds_expression tds e in
        AstTds.Retour (ne,ia)
      end

  | AstSyntax.AppelProc (n, le) ->
      begin
        match chercherGlobalement tds n with
        | None -> raise (IdentifiantNonDeclare n)
        | Some ia ->
          begin
            match info_ast_to_info ia with
            | InfoFun _ ->
              let l_ast = List.map (analyse_tds_expression tds) le in
              AstTds.AppelProc (ia, l_ast)
            | _ -> raise (MauvaiseUtilisationIdentifiant n)
          end
      end

  | AstSyntax.RetourVide ->
      begin
        match oia with
        | None -> raise RetourDansMain
        | Some ia -> AstTds.RetourVide ia
      end


(* analyse_tds_bloc : tds -> info_ast option -> AstSyntax.bloc -> AstTds.bloc *)
(* Paramètre tds : la table des symboles courante *)
(* Paramètre oia : None si le bloc li est dans le programme principal,
                   Some ia où ia est l'information associée à la fonction dans laquelle est le bloc li sinon *)
(* Paramètre li : liste d'instructions à analyser *)
(* Vérifie la bonne utilisation des identifiants et tranforme le bloc en un bloc de type AstTds.bloc *)
(* Erreur si mauvaise utilisation des identifiants *)
and analyse_tds_bloc tds oia li =
  let tdsbloc = creerTDSFille tds in
   let nli = List.map (analyse_tds_instruction tdsbloc oia) li in
   nli


(* analyse_tds_fonction : tds -> AstSyntax.fonction -> AstTds.fonction *)
(* Paramètre tds : la table des symboles courante *)
(* Paramètre : la fonction à analyser *)
(* Vérifie la bonne utilisation des identifiants et tranforme la fonction
en une fonction de type AstTds.fonction *)
(* Erreur si mauvaise utilisation des identifiants *)
let analyse_tds_fonction maintds (AstSyntax.Fonction(t,n,lp,li))  =
  match chercherLocalement maintds n with
  | Some _ -> raise (DoubleDeclaration n)
  | None ->
    let types_params = List.map (fun (_,t,_) -> t) lp in
    let refs_params = List.map (fun (is_ref,_,_) -> is_ref) lp in
    let info_fun = InfoFun (n, t, types_params, refs_params) in
    let info = info_to_info_ast info_fun in
    ajouter maintds n info;
    let tds_fonc = creerTDSFille maintds in
    let chercherGlobalement_aux (is_ref,a,id) rq = 
      match chercherLocalement tds_fonc id with 
        | Some _ -> raise (DoubleDeclaration id)
        | None ->
          let info_param = InfoVar (id, a, 0, "", is_ref) in
          let ia = info_to_info_ast info_param in
          ajouter tds_fonc id ia;
          (is_ref,a,ia)::rq
    in let lp_info_ast = (List.fold_right chercherGlobalement_aux lp []) in
      AstTds.Fonction (t,info,lp_info_ast,analyse_tds_bloc tds_fonc (Some info) li)


(* analyse_tds_enume : tds -> AstSyntax.enume -> AstTds.enume *)
(* Paramètre tds : la table des symboles courante *)
(* Paramètre : l'énumération à analyser *)
(* Vérifie la bonne utilisation des identifiants et tranforme l'énumération
en une énumération de type AstTds.enume *)
(* Erreur si double déclaration du type ou des valeurs *)
let analyse_tds_enume maintds (AstSyntax.Enume(nom_enum, valeurs)) =
  match chercherGlobalement maintds nom_enum with
  | Some _ -> raise (DoubleDeclaration nom_enum)
  | None ->
    let info_enum = InfoEnum (nom_enum, valeurs) in
    let ia_enum = info_to_info_ast info_enum in
    ajouter maintds nom_enum ia_enum;
    
    let add_value_with_index idx valeur =
      match chercherGlobalement maintds valeur with
      | Some _ -> raise (DoubleDeclaration valeur)
      | None ->
        let info_valeur = InfoEnumValue (valeur, nom_enum, idx) in
        let ia_valeur = info_to_info_ast info_valeur in
        ajouter maintds valeur ia_valeur;
        ia_valeur
    in
    let infos_valeurs = List.mapi add_value_with_index valeurs in
    AstTds.Enume (ia_enum, infos_valeurs)



(* analyser : AstSyntax.programme -> AstTds.programme *)
(* Paramètre : le programme à analyser *)
(* Vérifie la bonne utilisation des identifiants et tranforme le programme
en un programme de type AstTds.programme *)
(* Erreur si mauvaise utilisation des identifiants *)
let analyser (AstSyntax.Programme (enumerations, fonctions, prog)) =
  let tds = creerTDSMere () in
  let ne = List.map (analyse_tds_enume tds) enumerations in
  let nf = List.map (analyse_tds_fonction tds) fonctions in
  let nb = analyse_tds_bloc tds None prog in
  AstTds.Programme (ne, nf, nb)
