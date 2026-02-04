open Type

(* Interface des arbres abstraits *)
module type Ast =
sig
   type expression
   type instruction
   type fonction
   type programme
end


(* *************************************** *)
(* AST après la phase d'analyse syntaxique *)
(* *************************************** *)
module AstSyntax =
struct

(* Opérateurs unaires de Rat *)
type unaire = Numerateur | Denominateur

(* Opérateurs binaires de Rat *)
type binaire = Fraction | Plus | Mult | Equ | Inf

(* Expressions de Rat *)
type expression =
  (* Appel de fonction représenté par le nom de la fonction et la liste des paramètres réels *)
  | AppelFonction of string * expression list
  (* Accès à un identifiant représenté par son nom *)
  | Ident of string
  (* Booléen *)
  | Booleen of bool
  (* Entier *)
  | Entier of int
  (* Opération unaire représentée par l'opérateur et l'opérande *)
  | Unaire of unaire * expression
  (* Opération binaire représentée par l'opérateur, l'opérande gauche et l'opérande droite *)
  | Binaire of binaire * expression * expression
  (* Déréférencement d'un pointeur *)
  | Deref of expression
  (* Adresse d'une variable *)
  | Adresse of string
  (* Pointeur null *)
  | Null
  (* Allocation d'un nouveau pointeur *)
  | New of typ
  (* Référence pour passage par référence *)
  | Ref of string
  (* Valeur d'un type énuméré *)
  | EnumValue of string

(* Instructions de Rat *)
type bloc = instruction list
and instruction =
  (* Déclaration de variable représentée par son type, son nom et l'expression d'initialisation *)
  | Declaration of typ * string * expression
  (* Affectation d'une variable représentée par son nom et la nouvelle valeur affectée *)
  | Affectation of string * expression
  (* Affectation par déréférencement *)
  | AffectationDeref of expression * expression
  (* Déclaration d'une constante représentée par son nom et sa valeur (entier) *)
  | Constante of string * int
  (* Affichage d'une expression *)
  | Affichage of expression
  (* Conditionnelle représentée par la condition, le bloc then et le bloc else *)
  | Conditionnelle of expression * bloc * bloc
  (*Boucle TantQue représentée par la conditin d'arrêt de la boucle et le bloc d'instructions *)
  | TantQue of expression * bloc
  (* return d'une fonction *)
  | Retour of expression
  (* Appel de procédure comme instruction *)
  | AppelProc of string * expression list
  (* return sans valeur pour une procédure *)
  | RetourVide

(* Structure des fonctions de Rat *)
(* type de retour - nom - liste des paramètres (bool pour ref, type et nom) - corps de la fonction *)
type fonction = Fonction of typ * string * (bool * typ * string) list * bloc

(* Structure d'un type énuméré *)
(* nom du type - liste des valeurs *)
type enume = Enume of string * string list

(* Structure d'un programme Rat *)
(* liste des enums - liste de fonction - programme principal *)
type programme = Programme of enume list * fonction list * bloc

end


(* ********************************************* *)
(* AST après la phase d'analyse des identifiants *)
(* ********************************************* *)
module AstTds =
struct

  (* Expressions existantes dans notre langage *)
  (* ~ expression de l'AST syntaxique où les noms des identifiants ont été
  remplacés par les informations associées aux identificateurs *)
  type expression =
    | AppelFonction of Tds.info_ast * expression list
    | Ident of Tds.info_ast 
    | Booleen of bool
    | Entier of int
    | Unaire of AstSyntax.unaire * expression
    | Binaire of AstSyntax.binaire * expression * expression
    | Deref of expression
    | Adresse of Tds.info_ast
    | Null
    | New of typ
    | Ref of Tds.info_ast
    | EnumValue of Tds.info_ast

  (* instructions existantes dans notre langage *)
  (* ~ instruction de l'AST syntaxique où les noms des identifiants ont été
  remplacés par les informations associées aux identificateurs
  + suppression de nœuds (const) *)
  type bloc = instruction list
  and instruction =
    | Declaration of typ * Tds.info_ast * expression (* le nom de l'identifiant est remplacé par ses informations *)
    | Affectation of  Tds.info_ast * expression (* le nom de l'identifiant est remplacé par ses informations *)
    | AffectationDeref of expression * expression
    | Affichage of expression
    | Conditionnelle of expression * bloc * bloc
    | TantQue of expression * bloc
    | Retour of expression * Tds.info_ast  
    | AppelProc of Tds.info_ast * expression list
    | RetourVide of Tds.info_ast
    | Empty (* les nœuds ayant disparus: Const *)


  (* Structure des fonctions dans notre langage *)
  (* type de retour - informations associées à l'identificateur (dont son nom) - liste des paramètres (bool pour ref, type et information sur les paramètres) - corps de la fonction *)
  type fonction = Fonction of typ * Tds.info_ast * (bool * typ * Tds.info_ast ) list * bloc

  (* Structure d'un type énuméré *)
  type enume = Enume of Tds.info_ast * Tds.info_ast list

  (* Structure d'un programme dans notre langage *)
  type programme = Programme of enume list * fonction list * bloc

end


(* ******************************* *)
(* AST après la phase de typage *)
(* ******************************* *)
module AstType =
struct

(* Opérateurs unaires de Rat - résolution de la surcharge *)
type unaire = Numerateur | Denominateur

(* Opérateurs binaires existants dans Rat - résolution de la surcharge *)
type binaire = Fraction | PlusInt | PlusRat | MultInt | MultRat | EquInt | EquBool | EquEnum | Inf

(* Expressions existantes dans Rat *)
(* = expression de AstTds *)
type expression =
  | AppelFonction of Tds.info_ast * expression list
  | Ident of Tds.info_ast
  | Booleen of bool
  | Entier of int
  | Unaire of unaire * expression
  | Binaire of binaire * expression * expression
  | Deref of expression
  | Adresse of Tds.info_ast
  | Null
  | New of typ
  | Ref of Tds.info_ast
  | EnumValue of Tds.info_ast

(* instructions existantes Rat *)
(* = instruction de AstTds + informations associées aux identificateurs, mises à jour *)
(* + résolution de la surcharge de l'affichage *)
type bloc = instruction list
 and instruction =
  | Declaration of Tds.info_ast * expression
  | Affectation of Tds.info_ast * expression
  | AffectationDeref of expression * expression
  | AffichageInt of expression
  | AffichageRat of expression
  | AffichageBool of expression
  | AffichagePointeur of expression
  | AffichageEnum of expression
  | Conditionnelle of expression * bloc * bloc
  | TantQue of expression * bloc
  | Retour of expression * Tds.info_ast
  | AppelProc of Tds.info_ast * expression list
  | RetourVide of Tds.info_ast
  | Empty (* les nœuds ayant disparus: Const *)

(* informations associées à l'identificateur (dont son nom), liste des paramètres, corps *)
type fonction = Fonction of Tds.info_ast * Tds.info_ast list * bloc

(* Structure d'un type énuméré *)
type enume = Enume of Tds.info_ast * Tds.info_ast list

(* Structure d'un programme dans notre langage *)
type programme = Programme of enume list * fonction list * bloc

end

(* ******************************* *)
(* AST après la phase de placement *)
(* ******************************* *)
module AstPlacement =
struct

(* Expressions existantes dans notre langage *)
(* = expression de AstType  *)
type expression = AstType.expression

(* instructions existantes dans notre langage *)
type bloc = instruction list * int (* taille du bloc *)
 and instruction =
 | Declaration of Tds.info_ast * expression
 | Affectation of Tds.info_ast * expression
 | AffectationDeref of expression * expression
 | AffichageInt of expression
 | AffichageRat of expression
 | AffichageBool of expression
 | AffichagePointeur of expression
 | AffichageEnum of expression
 | Conditionnelle of expression * bloc * bloc
 | TantQue of expression * bloc
 | Retour of expression * int * int 
 | AppelProc of Tds.info_ast * expression list
 | RetourVide of Tds.info_ast * int 
 | Empty (* les nœuds ayant disparus: Const *)

(* informations associées à l'identificateur (dont son nom), liste de paramètres, corps, expression de retour *)
(* Plus besoin de la liste des paramètres mais on la garde pour les tests du placements mémoire *)
type fonction = Fonction of Tds.info_ast * Tds.info_ast list * bloc

(* Structure d'un type énuméré *)
type enume = Enume of Tds.info_ast * Tds.info_ast list

(* Structure d'un programme dans notre langage *)
type programme = Programme of enume list * fonction list * bloc

end
