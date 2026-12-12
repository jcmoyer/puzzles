with Ada.Containers.Vectors;
with Ada.Command_Line;
with Advent.IO;   use Advent.IO;
with Advent.Containers.String_Vectors;
with Ada.Text_IO; use Ada.Text_IO;
with Advent.Intervals;

procedure Day11 is
   subtype String_Vector is Advent.Containers.String_Vectors.Vector;

   subtype S64 is Long_Long_Integer;

   type Ast_Kind is (KInvalid, KAssign, KIf, KAdd, KSub, KGt, KLt, KValue, KAcc);
   type Ast_Id is new Positive;
   type Ast_Node (Kind : Ast_Kind := KInvalid) is record
      case Kind is
         when KAssign =>
            --  lhs always acc
            Assign_Expr : Ast_Id;

         when KValue =>
            Value_S64 : S64;

         when KAdd =>
            Add_Lhs, Add_Rhs : Ast_Id;

         when KSub =>
            Sub_Lhs, Sub_Rhs : Ast_Id;

         when KGt =>
            Gt_Lhs, Gt_Rhs : Ast_Id;

         when KLt =>
            Lt_Lhs, Lt_Rhs : Ast_Id;

         when KIf =>
            If_Cond, If_Stmt : Ast_Id;

         when others =>
            null;
      end case;
   end record;

   package Ast_Vectors is new
     Ada.Containers.Vectors (Index_Type => Ast_Id, Element_Type => Ast_Node);

   package Ast_Id_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => Ast_Id);

   subtype Ast_Storage is Ast_Vectors.Vector;

   subtype Program is Ast_Id_Vectors.Vector;

   package S64_Intervals is new Advent.Intervals (Element_Type => S64);

   Parse_Error : exception;

   procedure Render_Ast (File : File_Type; Ast : Ast_Storage; Id : Ast_Id) is
   begin
      case Ast (Id).Kind is
         when KAcc    =>
            Put (Standard_Error, "acc");

         when KAssign =>
            Put (File, "(assign acc ");
            Render_Ast (File, Ast, Ast (Id).Assign_Expr);
            Put (File, ")");

         when KValue  =>
            Put (File, Ast (Id).Value_S64'Image);

         when KAdd    =>
            Put (File, "(+ ");
            Render_Ast (File, Ast, Ast (Id).Add_Lhs);
            Put (File, " ");
            Render_Ast (File, Ast, Ast (Id).Add_Rhs);
            Put (File, ")");

         when KSub    =>
            Put (File, "(- ");
            Render_Ast (File, Ast, Ast (Id).Sub_Lhs);
            Put (File, " ");
            Render_Ast (File, Ast, Ast (Id).Sub_Rhs);
            Put (File, ")");

         when KGt     =>
            Put (File, "(> ");
            Render_Ast (File, Ast, Ast (Id).Gt_Lhs);
            Put (File, " ");
            Render_Ast (File, Ast, Ast (Id).Gt_Rhs);
            Put (File, ")");

         when KLt     =>
            Put (File, "(< ");
            Render_Ast (File, Ast, Ast (Id).Lt_Lhs);
            Put (File, " ");
            Render_Ast (File, Ast, Ast (Id).Lt_Rhs);
            Put (File, ")");

         when KIf     =>
            Put (File, "(if ");
            Render_Ast (File, Ast, Ast (Id).If_Cond);
            Put (File, " ");
            Render_Ast (File, Ast, Ast (Id).If_Stmt);
            Put (File, ")");

         when others  =>
            Put (File, "<unknown>");
      end case;
   end Render_Ast;

   function Create_Assign (Ast : in out Ast_Storage; Expr : Ast_Id) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KAssign, Assign_Expr => Expr));
      return Ast.Last_Index;
   end Create_Assign;

   function Create_Acc (Ast : in out Ast_Storage) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KAcc));
      return Ast.Last_Index;
   end Create_Acc;

   function Create_Add (Ast : in out Ast_Storage; Lhs, Rhs : Ast_Id) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KAdd, Add_Lhs => Lhs, Add_Rhs => Rhs));
      return Ast.Last_Index;
   end Create_Add;

   function Create_Sub (Ast : in out Ast_Storage; Lhs, Rhs : Ast_Id) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KSub, Sub_Lhs => Lhs, Sub_Rhs => Rhs));
      return Ast.Last_Index;
   end Create_Sub;

   function Create_Gt (Ast : in out Ast_Storage; Lhs, Rhs : Ast_Id) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KGt, Gt_Lhs => Lhs, Gt_Rhs => Rhs));
      return Ast.Last_Index;
   end Create_Gt;

   function Create_Lt (Ast : in out Ast_Storage; Lhs, Rhs : Ast_Id) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KLt, Lt_Lhs => Lhs, Lt_Rhs => Rhs));
      return Ast.Last_Index;
   end Create_Lt;

   function Create_If (Ast : in out Ast_Storage; Lhs, Rhs : Ast_Id) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KIf, If_Cond => Lhs, If_Stmt => Rhs));
      return Ast.Last_Index;
   end Create_If;

   function Create_Value (Ast : in out Ast_Storage; Value : S64) return Ast_Id is
   begin
      Ast.Append (Ast_Node'(Kind => KValue, Value_S64 => Value));
      return Ast.Last_Index;
   end Create_Value;

   function Is_Whitespace (Ch : Character) return Boolean
   is (Ch = ' ');
   function Is_Alpha (Ch : Character) return Boolean
   is (Ch in 'a' .. 'z');
   function Is_Numeric (Ch : Character) return Boolean
   is (Ch in '0' .. '9');

   procedure Parse_Line (Line : String; Ast : in out Ast_Storage; Prog : in out Program) is
      I : Positive := Line'First;

      function At_End return Boolean
      is (I = Line'Last + 1);

      function Current return Character
      is (Line (I));
      procedure Next is
      begin
         I := I + 1;
      end Next;

      function Try (S : String) return Boolean is
         Start : constant Positive := I;
      begin
         for Ch of S loop
            if At_End or else Current /= Ch then
               I := Start;
               return False;
            end if;
            Next;
         end loop;
         return True;
      end Try;

      procedure Expect (S : String) is
      begin
         for Ch of S loop
            if Current /= Ch then
               raise Parse_Error;
            end if;
            Next;
         end loop;
      end Expect;

      procedure Skip_Whitespace is
      begin
         while not At_End and then Is_Whitespace (Current) loop
            Next;
         end loop;
      end Skip_Whitespace;

      procedure Parse_Term (Id : out Ast_Id);

      procedure Parse_Binop (Lhs : Ast_Id; Id : out Ast_Id) is
         Rhs : Ast_Id;
      begin
         if Current = '+' then
            Next;
            Skip_Whitespace;
            Parse_Term (Rhs);
            Id := Create_Add (Ast, Lhs, Rhs);
         elsif Current = '-' then
            Next;
            Skip_Whitespace;
            Parse_Term (Rhs);
            Id := Create_Sub (Ast, Lhs, Rhs);
         elsif Current = '<' then
            Next;
            Skip_Whitespace;
            Parse_Term (Rhs);
            Id := Create_Lt (Ast, Lhs, Rhs);
         elsif Current = '>' then
            Next;
            Skip_Whitespace;
            Parse_Term (Rhs);
            Id := Create_Gt (Ast, Lhs, Rhs);
         else
            raise Parse_Error with "unexpected binop";
         end if;

         if not At_End
           and then
             (Current = '+' or else Current = '-' or else Current = '<' or else Current = '>')
         then
            Parse_Binop (Id, Id);
         end if;
      end Parse_Binop;

      procedure Parse_Statement_Postfix (Stmt : Ast_Id; Id : out Ast_Id) is
         Cond : Ast_Id;
      begin
         --  either wrap the incoming statement or return it as-is if no parse
         if Try ("if") then
            Skip_Whitespace;
            Parse_Term (Cond);
            Id := Create_If (Ast, Cond, Stmt);
         else
            Id := Stmt;
         end if;
      end Parse_Statement_Postfix;

      procedure Parse_Term (Id : out Ast_Id) is
         Int_First, Int_Last : Positive;
      begin
         if Is_Alpha (Current) then
            Expect ("acc");
            Id := Create_Acc (Ast);
         elsif Is_Numeric (Current) or else Current = '-' then
            Int_First := I;
            Int_Last := I;
            Next;
            while not At_End and then Is_Numeric (Current) loop
               Int_Last := I;
               Next;
            end loop;
            Id := Create_Value (Ast, S64'Value (Line (Int_First .. Int_Last)));
         end if;
         Skip_Whitespace;

         if not At_End
           and then
             (Current = '+' or else Current = '-' or else Current = '<' or else Current = '>')
         then
            Parse_Binop (Id, Id);
         end if;
      end Parse_Term;

      procedure Parse_Statement is
         Assign, Expr, Maybe_Postfix : Ast_Id;
      begin
         Expect ("acc = ");
         Parse_Term (Expr);
         Assign := Create_Assign (Ast, Expr);
         Parse_Statement_Postfix (Assign, Maybe_Postfix);
         Prog.Append (Maybe_Postfix);
      end Parse_Statement;
   begin
      Parse_Statement;
   end Parse_Line;

   function Eval_Expr (Ast : Ast_Storage; Id : Ast_Id; Acc : S64) return S64 is
   begin
      case Ast (Id).Kind is
         when KGt    =>
            if Eval_Expr (Ast, Ast (Id).Gt_Lhs, Acc) > Eval_Expr (Ast, Ast (Id).Gt_Rhs, Acc) then
               return 1;
            else
               return 0;
            end if;

         when KLt    =>
            if Eval_Expr (Ast, Ast (Id).Lt_Lhs, Acc) < Eval_Expr (Ast, Ast (Id).Lt_Rhs, Acc) then
               return 1;
            else
               return 0;
            end if;

         when KAdd   =>
            return Eval_Expr (Ast, Ast (Id).Add_Lhs, Acc) + Eval_Expr (Ast, Ast (Id).Add_Rhs, Acc);

         when KSub   =>
            return Eval_Expr (Ast, Ast (Id).Sub_Lhs, Acc) - Eval_Expr (Ast, Ast (Id).Sub_Rhs, Acc);

         when KAcc   =>
            return Acc;

         when KValue =>
            return Ast (Id).Value_S64;

         when others =>
            raise Program_Error with "invalid expression";

      end case;
   end Eval_Expr;

   function Eval_Stmt (Ast : Ast_Storage; Id : Ast_Id; Acc : S64) return S64 is
   begin
      case Ast (Id).Kind is
         when KIf     =>
            if Eval_Expr (Ast, Ast (Id).If_Cond, Acc) = 1 then
               return Eval_Stmt (Ast, Ast (Id).If_Stmt, Acc);
            else
               return Acc;
            end if;

         when KAssign =>
            return Eval_Expr (Ast, Ast (Id).Assign_Expr, Acc);

         when others  =>
            raise Program_Error with "invalid statement";
      end case;
   end Eval_Stmt;

   function Eval_Program (Ast : Ast_Storage; Prog : Program; Init_Acc : S64) return S64 is
      Acc : S64 := Init_Acc;
   begin
      for E of Prog loop
         Acc := Eval_Stmt (Ast, E, Acc);
      end loop;
      return Acc;
   end Eval_Program;

   Invalid_Structure : exception;

   function Count_Solutions (Ast : Ast_Storage; Prog : Program) return S64 is
      use S64_Intervals;

      I : Natural := Prog.Last_Index;

      procedure Handle_Add (M : in out S64_Intervals.Multi_Interval; Id : Ast_Id) is
      begin
         if Ast (Ast (Id).Add_Lhs).Kind = KValue and then Ast (Ast (Id).Add_Rhs).Kind = KAcc then
            Translate (M, -Ast (Ast (Id).Add_Lhs).Value_S64);
         elsif Ast (Ast (Id).Add_Lhs).Kind = KAcc and then Ast (Ast (Id).Add_Rhs).Kind = KValue
         then
            Translate (M, -Ast (Ast (Id).Add_Rhs).Value_S64);
         else
            raise Invalid_Structure with "expected + node with only one value";
         end if;
      end Handle_Add;

      procedure Handle_Sub (M : in out S64_Intervals.Multi_Interval; Id : Ast_Id) is
      begin
         if Ast (Ast (Id).Sub_Lhs).Kind = KValue and then Ast (Ast (Id).Sub_Rhs).Kind = KAcc then
            Negate (M);
            Translate (M, Ast (Ast (Id).Sub_Lhs).Value_S64);
         elsif Ast (Ast (Id).Sub_Lhs).Kind = KAcc and then Ast (Ast (Id).Sub_Rhs).Kind = KValue
         then
            raise Invalid_Structure with "acc - value not implemented";
         else
            raise Invalid_Structure
              with "expected - node with only one value @ Prog(" & I'Image & ")";
         end if;
      end Handle_Sub;

      --  Deletes the values that DON'T meet the condition
      --  for (< acc value), deletes everything >= value
      --  for (> acc value), deletes everything <= value
      procedure Filter_Interval_On_Condition (M : in out S64_Intervals.Multi_Interval; Id : Ast_Id)
      is
      begin
         if Ast (Id).Kind = KLt then
            if Ast (Ast (Id).Lt_Lhs).Kind = KAcc and Ast (Ast (Id).Lt_Rhs).Kind = KValue then
               Delete
                 (M,
                  S64_Intervals.Interval'
                    (Min => Ast (Ast (Id).Lt_Rhs).Value_S64, Max => S64'Last));
            else
               raise Invalid_Structure with "(< value acc) not implemented";
            end if;
         else
            if Ast (Ast (Id).Gt_Lhs).Kind = KAcc and Ast (Ast (Id).Gt_Rhs).Kind = KValue then
               Delete
                 (M,
                  S64_Intervals.Interval'
                    (Min => S64'First, Max => Ast (Ast (Id).Gt_Rhs).Value_S64));
            else
               raise Invalid_Structure with "(> value acc) not implemented";
            end if;
         end if;
      end Filter_Interval_On_Condition;

      --  Deletes the values that MEET the condition
      --  for (< acc value), deletes everything < value
      --  for (> acc value), deletes everything > value
      procedure Filter_Interval_On_Inverse_Condition
        (M : in out S64_Intervals.Multi_Interval; Id : Ast_Id) is
      begin
         if Ast (Id).Kind = KLt then
            if Ast (Ast (Id).Lt_Lhs).Kind = KAcc and Ast (Ast (Id).Lt_Rhs).Kind = KValue then
               Delete
                 (M,
                  S64_Intervals.Interval'
                    (Min => S64'First, Max => Ast (Ast (Id).Lt_Rhs).Value_S64 - 1));
            else
               raise Invalid_Structure with "(< value acc) not implemented";
            end if;
         else
            if Ast (Ast (Id).Gt_Lhs).Kind = KAcc and Ast (Ast (Id).Gt_Rhs).Kind = KValue then
               Delete
                 (M,
                  S64_Intervals.Interval'
                    (Min => Ast (Ast (Id).Gt_Rhs).Value_S64 + 1, Max => S64'Last));
            else
               raise Invalid_Structure with "(> value acc) not implemented";
            end if;
         end if;
      end Filter_Interval_On_Inverse_Condition;

      M      : S64_Intervals.Multi_Interval;
      Branch : S64_Intervals.Multi_Interval;
   begin
      Insert (M, S64_Intervals.Singleton (2026));
      while I >= Prog.First_Index loop
         case Ast (Prog (I)).Kind is
            when KAssign =>
               if Ast (Ast (Prog (I)).Assign_Expr).Kind = KAdd then
                  Handle_Add (M, Ast (Prog (I)).Assign_Expr);
               elsif Ast (Ast (Prog (I)).Assign_Expr).Kind = KSub then
                  Handle_Sub (M, Ast (Prog (I)).Assign_Expr);
               end if;

            when KIf     =>
               Branch := Copy (M);
               --  take the values out of M that meet the condition as these will be remapped
               Filter_Interval_On_Inverse_Condition (M, Ast (Prog (I)).If_Cond);
               if Ast (Ast (Ast (Prog (I)).If_Stmt).Assign_Expr).Kind = KAdd then
                  Handle_Add (Branch, Ast (Ast (Prog (I)).If_Stmt).Assign_Expr);
               elsif Ast (Ast (Ast (Prog (I)).If_Stmt).Assign_Expr).Kind = KSub then
                  Handle_Sub (Branch, Ast (Ast (Prog (I)).If_Stmt).Assign_Expr);
               end if;
               Filter_Interval_On_Condition (Branch, Ast (Prog (I)).If_Cond);
               Insert (M, Branch);

            --  Put (Standard_Error, "Branch: ");
            --  for I in S64_Intervals.First_Index (Branch) .. S64_Intervals.Last_Index (Branch)
            --  loop
            --     Put
            --       (Standard_Error,
            --        S64_Intervals.Element (Branch, I).Min'Image
            --        & ".."
            --        & S64_Intervals.Element (Branch, I).Max'Image);
            --  end loop;
            --  New_Line (Standard_Error);

            when others  =>
               raise Program_Error with "unexpected top level";
         end case;
         --  Render_Ast (Standard_Error, Ast, Prog (I));
         --  New_Line (Standard_Error);
         --  for I in S64_Intervals.First_Index (M) .. S64_Intervals.Last_Index (M) loop
         --     Put
         --       (Standard_Error,
         --        S64_Intervals.Element (M, I).Min'Image
         --        & ".."
         --        & S64_Intervals.Element (M, I).Max'Image);
         --  end loop;
         --  New_Line (Standard_Error);
         --  Put_Line
         --    (Standard_Error,
         --     "current = " & I'Image & " | count = " & S64_Intervals.Count (M)'Image);

         I := I - 1;
      end loop;
      return S64_Intervals.Count (M);
   end Count_Solutions;

   Lines : constant String_Vector := Read_All_Lines (Ada.Command_Line.Argument (1));
   Ast   : Ast_Storage;
   Prog  : Program;

begin
   for Line of Lines loop
      Parse_Line (Line, Ast, Prog);
   end loop;

   for I in Prog.First_Index .. Prog.Last_Index loop
      Put (Standard_Error, I'Image & ": ");
      Render_Ast (Standard_Error, Ast, Prog (I));
      New_Line (Standard_Error);
   end loop;

   Solution (Eval_Program (Ast, Prog, 2026));
   Solution (Count_Solutions (Ast, Prog));
end Day11;
