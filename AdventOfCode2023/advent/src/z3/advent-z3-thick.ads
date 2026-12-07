with Ada.Finalization; use Ada.Finalization;

package Advent.Z3.Thick is

   Z3_Error : exception;

   type Context is new Limited_Controlled with record
      Raw : Z3_context;
   end record;

   type Context_Ptr is access constant Context;

   type Ast is record
      Ctx : Context_Ptr;
      Raw : Z3_ast;
   end record;

   type Ast_Array is array (Positive range <>) of aliased Ast;

   overriding
   procedure Initialize (Ctx : in out Context);

   overriding
   procedure Finalize (Ctx : in out Context);

   function Int (Ctx : Context; Name : String) return Ast;
   function Int (Ctx : Context; Value : Integer) return Ast;

   function Real (Ctx : Context; Name : String) return Ast;

   function Is_Bool_Sort (A : Ast) return Boolean;

   --  Wraps Z3_mk_bv_sort
   function BV (Ctx : Context; Name : String; Size : Positive) return Ast;

   --  Wraps Z3_mk_gt
   function GT (A, B : Ast) return Ast;
   function ">" (A, B : Ast) return Ast renames GT;

   --  Wraps Z3_mk_ge
   function GE (A, B : Ast) return Ast;
   function ">=" (A, B : Ast) return Ast renames GE;

   --  Wraps Z3_mk_lt
   function LT (A, B : Ast) return Ast;
   function "<" (A, B : Ast) return Ast renames LT;

   --  Wraps Z3_mk_le
   function LE (A, B : Ast) return Ast;
   function "<=" (A, B : Ast) return Ast renames LE;

   --  Wraps Z3_mk_eq
   function EQ (A, B : Ast) return Ast;
   function "=" (A, B : Ast) return Ast renames EQ;

   --  This is not in the Z3 API, but it is implemented as (not (= A B))
   function NE (A, B : Ast) return Ast;
   function "/=" (A, B : Ast) return Ast renames NE;

   --  Wraps Z3_mk_add
   function Add (Args : Ast_Array) return Ast;
   function "+" (A, B : Ast) return Ast;

   --  Wraps Z3_mk_sub
   function Sub (Args : Ast_Array) return Ast;
   function "-" (A, B : Ast) return Ast;

   --  Wraps Z3_mk_mul
   function Mul (Args : Ast_Array) return Ast;
   function "*" (A, B : Ast) return Ast;

   --  Wraps Z3_mk_div
   function Div (A, B : Ast) return Ast;
   function "/" (A, B : Ast) return Ast;

   --  When A and B are boolean sort, returns `A logical and B`
   --  When A and B are bv sort, returns `A bitwise and B`
   --  Error in all other cases
   function "and" (A, B : Ast) return Ast;

   function "not" (A : Ast) return Ast
   with Pre => Is_Bool_Sort (A);

   type Model is new Controlled with record
      Ctx : Context_Ptr;
      Raw : Z3_model;
   end record;

   package Solvers is
      type Solver is new Controlled with record
         Ctx : Context_Ptr;
         Raw : Z3_solver;
      end record;

      function Get_Model (Sol : Solver) return Model;
      procedure Assert (Sol : Solver; A : Ast);
      function Check (Sol : Solver) return Z3_lbool;

      type Optimize is new Controlled with record
         Ctx : Context_Ptr;
         Raw : Z3_optimize;
      end record;

      function Get_Model (Opt : Optimize) return Model;
      procedure Assert (Opt : Optimize; A : Ast);
      function Check (Opt : Optimize) return Z3_lbool;
      procedure Maximize (Opt : Optimize; A : Ast);
      procedure Minimize (Opt : Optimize; A : Ast);
   end Solvers;
   use Solvers;

   function Create_Solver (Ctx : aliased Context) return Solvers.Solver;
   function Create_Optimize (Ctx : aliased Context) return Solvers.Optimize;

   function To_String (M : Model) return String;

   function Eval (M : Model; A : Ast) return Ast;

   function To_String (A : Ast) return String;
   function To_Integer (A : Ast) return Integer;

end Advent.Z3.Thick;
