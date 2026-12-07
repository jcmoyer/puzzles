with System;

package body Advent.Z3.Thick is

   overriding
   procedure Initialize (Ctx : in out Context) is
   begin
      Ctx.Raw := Z3_mk_context (Z3_mk_config);
   end Initialize;

   overriding
   procedure Finalize (Ctx : in out Context) is
   begin
      Z3_del_context (Ctx.Raw);
   end Finalize;

   function Is_Bool_Sort (A : Ast) return Boolean is
      A_Sort : constant Z3_sort := Z3_get_sort (A.Ctx.Raw, A.Raw);
      A_Kind : constant Z3_sort_kind := Z3_get_sort_kind (A.Ctx.Raw, A_Sort);
   begin
      return A_Kind = Z3_BOOL_SORT;
   end Is_Bool_Sort;

   function Int (Ctx : Context; Name : String) return Ast is
      C_Name : constant Z3_string := To_C (Name);

      Sort : Z3_sort;
      Sym  : Z3_symbol;
   begin
      Sort := Z3_mk_int_sort (Ctx.Raw);
      Sym := Z3_mk_string_symbol (Ctx.Raw, C_Name);
      return (Ctx => Ctx'Unrestricted_Access, Raw => Z3_mk_const (Ctx.Raw, Sym, Sort));
   end Int;

   function Int (Ctx : Context; Value : Integer) return Ast is
      Sort : Z3_sort;
   begin
      Sort := Z3_mk_int_sort (Ctx.Raw);
      return
        (Ctx => Ctx'Unrestricted_Access,
         Raw => Z3_mk_int (Ctx.Raw, Interfaces.C.int (Value), Sort));
   end Int;

   function Real (Ctx : Context; Name : String) return Ast is
      C_Name : constant Z3_string := To_C (Name);

      Sort : Z3_sort;
      Sym  : Z3_symbol;
   begin
      Sort := Z3_mk_real_sort (Ctx.Raw);
      Sym := Z3_mk_string_symbol (Ctx.Raw, C_Name);
      return (Ctx => Ctx'Unrestricted_Access, Raw => Z3_mk_const (Ctx.Raw, Sym, Sort));
   end Real;

   function BV (Ctx : Context; Name : String; Size : Positive) return Ast is
      C_Name : constant Z3_string := To_C (Name);
      Sort   : Z3_sort;
      Sym    : Z3_symbol;
   begin
      Sort := Z3_mk_bv_sort (Ctx.Raw, unsigned (Size));
      Sym := Z3_mk_string_symbol (Ctx.Raw, C_Name);
      return (Ctx => Ctx'Unrestricted_Access, Raw => Z3_mk_const (Ctx.Raw, Sym, Sort));
   end BV;

   function Create_Solver (Ctx : aliased Context) return Solver is
      S : Solver;
   begin
      S.Raw := Z3_mk_solver (Ctx.Raw);
      S.Ctx := Ctx'Unchecked_Access;
      Z3_solver_inc_ref (Ctx.Raw, S.Raw);
      return S;
   end Create_Solver;

   function Create_Optimize (Ctx : aliased Context) return Optimize is
      S : Optimize;
   begin
      S.Raw := Z3_mk_optimize (Ctx.Raw);
      S.Ctx := Ctx'Unchecked_Access;
      Z3_optimize_inc_ref (Ctx.Raw, S.Raw);
      return S;
   end Create_Optimize;

   function GT (A, B : Ast) return Ast is
   begin
      return (Ctx => A.Ctx, Raw => Z3_mk_gt (A.Ctx.Raw, A.Raw, B.Raw));
   end GT;

   function GE (A, B : Ast) return Ast is
   begin
      return (Ctx => A.Ctx, Raw => Z3_mk_ge (A.Ctx.Raw, A.Raw, B.Raw));
   end GE;

   function LT (A, B : Ast) return Ast is
   begin
      return (Ctx => A.Ctx, Raw => Z3_mk_lt (A.Ctx.Raw, A.Raw, B.Raw));
   end LT;

   function LE (A, B : Ast) return Ast is
   begin
      return (Ctx => A.Ctx, Raw => Z3_mk_le (A.Ctx.Raw, A.Raw, B.Raw));
   end LE;

   function EQ (A, B : Ast) return Ast is
   begin
      return (Ctx => A.Ctx, Raw => Z3_mk_eq (A.Ctx.Raw, A.Raw, B.Raw));
   end EQ;

   function NE (A, B : Ast) return Ast is
   begin
      return not (A = B);
   end NE;

   function Add (Args : Ast_Array) return Ast is
      C_Array : Z3_ast_array (0 .. Args'Length - 1);
      Result  : Ast;
      Ctx     : constant Context_Ptr := Args (Args'First).Ctx;
   begin
      for Arg_I in Args'Range loop
         C_Array (C_Array'First + Arg_I - Args'First) := Args (Arg_I).Raw;
      end loop;
      Result.Ctx := Ctx;
      Result.Raw := Z3_mk_add (Ctx.Raw, Args'Length, C_Array (C_Array'First)'Unchecked_Access);
      return Result;
   end Add;

   function "+" (A, B : Ast) return Ast is
   begin
      return Add ((A, B));
   end "+";

   function Sub (Args : Ast_Array) return Ast is
      C_Array : Z3_ast_array (0 .. Args'Length - 1);
      Result  : Ast;
      Ctx     : constant Context_Ptr := Args (Args'First).Ctx;
   begin
      for Arg_I in Args'Range loop
         C_Array (C_Array'First + Arg_I - Args'First) := Args (Arg_I).Raw;
      end loop;
      Result.Ctx := Ctx;
      Result.Raw := Z3_mk_sub (Ctx.Raw, Args'Length, C_Array (C_Array'First)'Unchecked_Access);
      return Result;
   end Sub;

   function "-" (A, B : Ast) return Ast is
   begin
      return Sub ((A, B));
   end "-";

   function Mul (Args : Ast_Array) return Ast is
      C_Array : Z3_ast_array (0 .. Args'Length - 1);
      Result  : Ast;
      Ctx     : constant Context_Ptr := Args (Args'First).Ctx;
   begin
      for Arg_I in Args'Range loop
         C_Array (C_Array'First + Arg_I - Args'First) := Args (Arg_I).Raw;
      end loop;
      Result.Ctx := Ctx;
      Result.Raw := Z3_mk_mul (Ctx.Raw, Args'Length, C_Array (C_Array'First)'Unchecked_Access);
      return Result;
   end Mul;

   function "*" (A, B : Ast) return Ast is
   begin
      return Mul ((A, B));
   end "*";

   --  Wraps Z3_mk_div
   function Div (A, B : Ast) return Ast is
      Result : Ast;
      Ctx    : constant Context_Ptr := A.Ctx;
   begin
      Result.Ctx := Ctx;
      Result.Raw := Z3_mk_div (Ctx.Raw, A.Raw, B.Raw);
      return Result;
   end Div;

   function "/" (A, B : Ast) return Ast is
   begin
      return Div (A, B);
   end "/";

   function LAnd (Args : Ast_Array) return Ast is
      C_Array : Z3_ast_array (0 .. Args'Length - 1);
      Result  : Ast;
      Ctx     : constant Context_Ptr := Args (Args'First).Ctx;
   begin
      for Arg_I in Args'Range loop
         C_Array (C_Array'First + Arg_I - Args'First) := Args (Arg_I).Raw;
      end loop;
      Result.Ctx := Ctx;
      Result.Raw := Z3_mk_and (Ctx.Raw, Args'Length, C_Array (C_Array'First)'Unchecked_Access);
      return Result;
   end LAnd;

   function BAnd (A, B : Ast) return Ast is
   begin
      return (Ctx => A.Ctx, Raw => Z3_mk_bvand (A.Ctx.Raw, A.Raw, B.Raw));
   end BAnd;

   function "and" (A, B : Ast) return Ast is
      A_Sort : constant Z3_sort := Z3_get_sort (A.Ctx.Raw, A.Raw);
      B_Sort : constant Z3_sort := Z3_get_sort (B.Ctx.Raw, B.Raw);

      A_Kind : constant Z3_sort_kind := Z3_get_sort_kind (A.Ctx.Raw, A_Sort);
      B_Kind : constant Z3_sort_kind := Z3_get_sort_kind (B.Ctx.Raw, B_Sort);
   begin
      if A_Kind /= B_Kind then
         raise Z3_Error with "A and B must have the same kind";
      end if;

      if A_Kind = Z3_BOOL_SORT then
         return LAnd ((A, B));
      elsif A_Kind = Z3_BV_SORT then
         return BAnd (A, B);
      else
         raise Z3_Error with "unsupported sorts for operator `and`";
      end if;
   end "and";

   function "not" (A : Ast) return Ast is
   begin
      return (Ctx => A.Ctx, Raw => Z3_mk_not (A.Ctx.Raw, A.Raw));
   end "not";

   package body Solvers is
      function Get_Model (Sol : Solver) return Model is
         M : Model;
      begin
         M.Ctx := Sol.Ctx;
         M.Raw := Z3_solver_get_model (Sol.Ctx.Raw, Sol.Raw);
         return M;
      end Get_Model;

      procedure Assert (Sol : Solver; A : Ast) is
      begin
         Z3_solver_assert (Sol.Ctx.Raw, Sol.Raw, A.Raw);
      end Assert;

      function Check (Sol : Solver) return Z3_lbool is
      begin
         return Z3_solver_check (Sol.Ctx.Raw, Sol.Raw);
      end Check;

      function Get_Model (Opt : Optimize) return Model is
         M : Model;
      begin
         M.Ctx := Opt.Ctx;
         M.Raw := Z3_optimize_get_model (Opt.Ctx.Raw, Opt.Raw);
         return M;
      end Get_Model;

      procedure Assert (Opt : Optimize; A : Ast) is
      begin
         Z3_optimize_assert (Opt.Ctx.Raw, Opt.Raw, A.Raw);
      end Assert;

      function Check (Opt : Optimize) return Z3_lbool is
      begin
         return Z3_optimize_check (Opt.Ctx.Raw, Opt.Raw, 0, null);
      end Check;

      procedure Maximize (Opt : Optimize; A : Ast) is
         --  TODO: what is this return value?
         Unused : unsigned;
         pragma Unreferenced (Unused);
      begin
         Unused := Z3_optimize_maximize (Opt.Ctx.Raw, Opt.Raw, A.Raw);
      end Maximize;

      procedure Minimize (Opt : Optimize; A : Ast) is
         --  TODO: what is this return value?
         Unused : unsigned;
         pragma Unreferenced (Unused);
      begin
         Unused := Z3_optimize_minimize (Opt.Ctx.Raw, Opt.Raw, A.Raw);
      end Minimize;
   end Solvers;

   function To_String (M : Model) return String is
      C_String : chars_ptr;
   begin
      C_String := Z3_model_to_string (M.Ctx.Raw, M.Raw);
      return Value (C_String);
   end To_String;

   function Eval (M : Model; A : Ast) return Ast is
      Result : Ast;
   begin
      Result.Ctx := M.Ctx;
      Result.Raw := Z3_ast (System.Null_Address);
      if Z3_model_eval (M.Ctx.Raw, M.Raw, A.Raw, False, Result.Raw) then
         return Result;
      else
         raise Z3_Error with "model could not be evaluated";
      end if;
   end Eval;

   function To_String (A : Ast) return String is
   begin
      return Value (Z3_ast_to_string (A.Ctx.Raw, A.Raw));
   end To_String;

   function To_Integer (A : Ast) return Integer is
   begin
      return Integer'Value (Value (Z3_get_numeral_string (A.Ctx.Raw, A.Raw)));
   end To_Integer;

end Advent.Z3.Thick;
