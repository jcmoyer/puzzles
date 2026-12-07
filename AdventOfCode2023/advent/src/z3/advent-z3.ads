with System;
with Interfaces.C;         use Interfaces.C;
with Interfaces.C.Strings; use Interfaces.C.Strings;

package Advent.Z3 is

   type Z3_config is new System.Address;
   type Z3_context is new System.Address;
   type Z3_solver is new System.Address;
   type Z3_sort is new System.Address;
   type Z3_symbol is new System.Address;
   type Z3_ast is new System.Address;
   type Z3_model is new System.Address;
   type Z3_optimize is new System.Address;

   type Z3_string is new char_array;

   type Z3_lbool is new int;
   Z3_L_FALSE : constant Z3_lbool := -1;
   Z3_L_UNDEF : constant Z3_lbool := 0;
   Z3_L_TRUE  : constant Z3_lbool := 1;

   type Z3_sort_kind is new int;
   Z3_UNINTERPRETED_SORT  : constant Z3_sort_kind := 0;
   Z3_BOOL_SORT           : constant Z3_sort_kind := 1;
   Z3_INT_SORT            : constant Z3_sort_kind := 2;
   Z3_REAL_SORT           : constant Z3_sort_kind := 3;
   Z3_BV_SORT             : constant Z3_sort_kind := 4;
   Z3_ARRAY_SORT          : constant Z3_sort_kind := 5;
   Z3_DATATYPE_SORT       : constant Z3_sort_kind := 6;
   Z3_RELATION_SORT       : constant Z3_sort_kind := 7;
   Z3_FINITE_DOMAIN_SORT  : constant Z3_sort_kind := 8;
   Z3_FLOATING_POINT_SORT : constant Z3_sort_kind := 9;
   Z3_ROUNDING_MODE_SORT  : constant Z3_sort_kind := 10;
   Z3_SEQ_SORT            : constant Z3_sort_kind := 11;
   Z3_RE_SORT             : constant Z3_sort_kind := 12;
   Z3_CHAR_SORT           : constant Z3_sort_kind := 13;
   Z3_TYPE_VAR            : constant Z3_sort_kind := 14;
   Z3_UNKNOWN_SORT        : constant Z3_sort_kind := 1000;

   --  TODO: C API takes `Z3_ast const[]` this pollutes our bindings a bit
   --  would like the simplicity of System.Address but that is less typesafe than C
   type Z3_ast_array is array (Natural range <>) of aliased Z3_ast with Convention => C;
   type Z3_ast_array_ptr is access constant Z3_ast with Convention => C;

   function Z3_mk_config return Z3_config
   with Convention => C, Import => True, External_Name => "Z3_mk_config";

   function Z3_mk_context (c : Z3_config) return Z3_context
   with Convention => C, Import => True, External_Name => "Z3_mk_context";

   procedure Z3_del_context (c : Z3_context)
   with Convention => C, Import => True, External_Name => "Z3_del_context";

   function Z3_mk_solver (c : Z3_context) return Z3_solver
   with Convention => C, Import => True, External_Name => "Z3_mk_solver";

   procedure Z3_solver_inc_ref (c : Z3_context; s : Z3_solver)
   with Convention => C, Import => True, External_Name => "Z3_solver_inc_ref";

   procedure Z3_solver_dec_ref (c : Z3_context; s : Z3_solver)
   with Convention => C, Import => True, External_Name => "Z3_solver_dec_ref";

   function Z3_mk_int_sort (c : Z3_context) return Z3_sort
   with Convention => C, Import => True, External_Name => "Z3_mk_int_sort";

   function Z3_mk_real_sort (c : Z3_context) return Z3_sort
   with Convention => C, Import => True, External_Name => "Z3_mk_real_sort";

   function Z3_mk_bool_sort (c : Z3_context) return Z3_sort
   with Convention => C, Import => True, External_Name => "Z3_mk_bool_sort";

   function Z3_mk_bv_sort (c : Z3_context; sz : unsigned) return Z3_sort
   with Convention => C, Import => True, External_Name => "Z3_mk_bv_sort";

   function Z3_mk_string_symbol (c : Z3_context; s : Z3_string) return Z3_symbol
   with Convention => C, Import => True, External_Name => "Z3_mk_string_symbol";

   function Z3_mk_const (c : Z3_context; s : Z3_symbol; ty : Z3_sort) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_const";

   function Z3_mk_int (c : Z3_context; v : int; ty : Z3_sort) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_int";

   function Z3_mk_lt (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_lt";

   function Z3_mk_le (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_le";

   function Z3_mk_gt (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_gt";

   function Z3_mk_ge (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_ge";

   --  Z3_ast Z3_API Z3_mk_bvnot(Z3_context c, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_bvredand(Z3_context c, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_bvredor(Z3_context c, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_bvand(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvor(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvxor(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvnand(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvnor(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvxnor(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvneg(Z3_context c, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_bvadd(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvsub(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvmul(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvudiv(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvsdiv(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvurem(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvsrem(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvsmod(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvult(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvslt(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvule(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvsle(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvuge(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvsge(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvugt(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvsgt(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_concat(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_extract(Z3_context c, unsigned high, unsigned low, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_sign_ext(Z3_context c, unsigned i, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_zero_ext(Z3_context c, unsigned i, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_repeat(Z3_context c, unsigned i, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_bit2bool(Z3_context c, unsigned i, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_bvshl(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvlshr(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_bvashr(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_rotate_left(Z3_context c, unsigned i, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_rotate_right(Z3_context c, unsigned i, Z3_ast t1);
   --  Z3_ast Z3_API Z3_mk_ext_rotate_left(Z3_context c, Z3_ast t1, Z3_ast t2);
   --  Z3_ast Z3_API Z3_mk_ext_rotate_right(Z3_context c, Z3_ast t1, Z3_ast t2);

   function Z3_mk_eq (c : Z3_context; l : Z3_ast; r : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_eq";

   function Z3_mk_distinct
     (c : Z3_context; num_args : unsigned; args : Z3_ast_array_ptr) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_distinct";

   function Z3_mk_not (c : Z3_context; a : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_not";

   function Z3_mk_ite (c : Z3_context; t1, t2, t3 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_ite";

   function Z3_mk_iff (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_iff";

   function Z3_mk_implies (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_implies";

   function Z3_mk_xor (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_xor";

   function Z3_mk_and (c : Z3_context; num_args : unsigned; args : Z3_ast_array_ptr) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_and";

   function Z3_mk_or (c : Z3_context; num_args : unsigned; args : Z3_ast_array_ptr) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_or";

   function Z3_mk_add (c : Z3_context; num_args : unsigned; args : Z3_ast_array_ptr) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_add";

   function Z3_mk_sub (c : Z3_context; num_args : unsigned; args : Z3_ast_array_ptr) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_sub";

   function Z3_mk_bvand (c : Z3_context; t1, t2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_bvand";

   function Z3_mk_mul (c : Z3_context; num_args : unsigned; args : Z3_ast_array_ptr) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_mul";

   function Z3_mk_div (c : Z3_context; arg1, arg2 : Z3_ast) return Z3_ast
   with Convention => C, Import => True, External_Name => "Z3_mk_div";

   procedure Z3_solver_assert (c : Z3_context; s : Z3_solver; a : Z3_ast)
   with Convention => C, Import => True, External_Name => "Z3_solver_assert";

   function Z3_solver_check (c : Z3_context; s : Z3_solver) return Z3_lbool
   with Convention => C, Import => True, External_Name => "Z3_solver_check";

   function Z3_solver_get_model (c : Z3_context; s : Z3_solver) return Z3_model
   with Convention => C, Import => True, External_Name => "Z3_solver_get_model";

   function Z3_get_sort (c : Z3_context; a : Z3_ast) return Z3_sort
   with Convention => C, Import => True, External_Name => "Z3_get_sort";

   function Z3_get_sort_kind (c : Z3_context; t : Z3_sort) return Z3_sort_kind
   with Convention => C, Import => True, External_Name => "Z3_get_sort_kind";

   --  TODO: returns Z3_string in header, but we defined it to char_array.
   --  Which should it be?
   function Z3_model_to_string (c : Z3_context; m : Z3_model) return chars_ptr
   with Convention => C, Import => True, External_Name => "Z3_model_to_string";

   function Z3_model_eval
     (c : Z3_context; m : Z3_model; t : Z3_ast; model_completion : Boolean; v : out Z3_ast)
      return Boolean
   with Convention => C, Import => True, External_Name => "Z3_model_eval";

   function Z3_ast_to_string (c : Z3_context; a : Z3_ast) return chars_ptr
   with Convention => C, Import => True, External_Name => "Z3_ast_to_string";

   function Z3_get_numeral_string (c : Z3_context; a : Z3_ast) return chars_ptr
   with Convention => C, Import => True, External_Name => "Z3_get_numeral_string";

   --
   --  z3_optimization.h
   --

   function Z3_mk_optimize (c : Z3_context) return Z3_optimize
   with Convention => C, Import => True, External_Name => "Z3_mk_optimize";

   procedure Z3_optimize_inc_ref (c : Z3_context; d : Z3_optimize)
   with Convention => C, Import => True, External_Name => "Z3_optimize_inc_ref";

   procedure Z3_optimize_dec_ref (c : Z3_context; d : Z3_optimize)
   with Convention => C, Import => True, External_Name => "Z3_optimize_dec_ref";

   function Z3_optimize_maximize (c : Z3_context; o : Z3_optimize; t : Z3_ast) return unsigned
   with Convention => C, Import => True, External_Name => "Z3_optimize_maximize";

   function Z3_optimize_minimize (c : Z3_context; o : Z3_optimize; t : Z3_ast) return unsigned
   with Convention => C, Import => True, External_Name => "Z3_optimize_minimize";

   function Z3_optimize_get_model (c : Z3_context; o : Z3_optimize) return Z3_model
   with Convention => C, Import => True, External_Name => "Z3_optimize_get_model";

   procedure Z3_optimize_assert (c : Z3_context; o : Z3_optimize; a : Z3_ast)
   with Convention => C, Import => True, External_Name => "Z3_optimize_assert";

   function Z3_optimize_check
     (c : Z3_context; o : Z3_optimize; num_assumptions : unsigned; assumptions : Z3_ast_array_ptr)
      return Z3_lbool
   with Convention => C, Import => True, External_Name => "Z3_optimize_check";
end Advent.Z3;
