with Advent.IO;               use Advent.IO;
with Advent.Containers.String_Vectors;
with Advent.Strings;          use Advent.Strings;
with Ada.Command_Line;
with Ada.Characters.Handling; use Ada.Characters.Handling;
with Ada.Containers.Vectors;
with Ada.Strings.Fixed;       use Ada.Strings.Fixed;
with Ada.Containers.Hashed_Sets;

procedure Day05 is
   subtype String_Vector is Advent.Containers.String_Vectors.Vector;

   type Button_Op is (Invalid, Append, Replace, Multiply, Divide, Backspace, Octal);

   type Digit is range 0 .. 9;

   function To_Digit (C : Character) return Digit
   is (Digit (Character'Pos (C) - Character'Pos ('0')));

   type Button (Op : Button_Op := Invalid) is record
      case Op is
         when Append =>
            Append_Digit : Digit;

         when Replace =>
            Replace_From, Replace_To : Digit;

         when Multiply =>
            Multiply_By : Natural;

         when Divide =>
            Divide_By : Natural;

         when Invalid | Backspace | Octal =>
            null;
      end case;
   end record;

   package Button_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => Button);

   type Search_State is record
      Value   : Natural;
      Presses : Natural;
   end record;

   package Search_State_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => Search_State);

   use type Ada.Containers.Hash_Type;
   function Hash (N : Natural) return Ada.Containers.Hash_Type
   is (Ada.Containers.Hash_Type (N) * 73_856_093);

   package Natural_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Natural,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   function Octal (N : Natural) return String is
      S : String (1 .. 16) := (others => '0');
      I : Natural := S'Last;
      V : Natural := N;
   begin
      while V > 0 loop
         S (I) := Character'Val (Character'Pos ('0') + (V rem 8));
         V := V / 8;
         I := I - 1;
      end loop;
      return S;
   end Octal;

   function Octal (N : Natural) return Natural is
      S : constant String := Octal (N);
   begin
      return Natural'Value (S);
   end Octal;

   function Replace_Digits (N : Natural; From, To : Digit) return Natural is
      K : Natural := N;
      P : Natural := 1;
      D : Natural := 0;
      R : Natural := 0;
   begin
      if K = 0 and then From = 0 then
         return Natural (To);
      end if;
      while K /= 0 loop
         D := K rem 10;
         if Digit (D) = From then
            R := R + P * Natural (To);
         else
            R := R + P * D;
         end if;
         P := P * 10;
         K := K / 10;
      end loop;
      return R;
   end Replace_Digits;

   function Apply_Button (State : Search_State; B : Button) return Search_State is
      New_State : Search_State;
   begin
      New_State.Presses := State.Presses + 1;
      case B.Op is
         when Invalid   =>
            null;

         when Append    =>
            New_State.Value := State.Value * 10 + Natural (B.Append_Digit);

         when Replace   =>
            New_State.Value := Replace_Digits (State.Value, B.Replace_From, B.Replace_To);

         when Multiply  =>
            New_State.Value := State.Value * B.Multiply_By;

         when Divide    =>
            New_State.Value := State.Value / B.Divide_By;

         when Backspace =>
            New_State.Value := State.Value / 10;

         when Octal     =>
            New_State.Value := Octal (State.Value);
      end case;
      return New_State;
   end Apply_Button;

   type Search_Control is record
      Record_Solution : Boolean;
      Continue_Search : Boolean;
      Record_Seen     : Boolean;
   end record;

   function Three_Presses (State : Search_State) return Search_Control
   is ((Record_Solution => State.Presses = 3,
        Continue_Search => State.Presses < 3,
        Record_Seen     => False));

   function Four_Digits (State : Search_State) return Search_Control
   is ((Record_Solution => State.Value <= 9999,
        Continue_Search => State.Value <= 9999,
        Record_Seen     => True));

   type Solution_Evaluator is access function (State : Search_State) return Search_Control;

   function Solve (Buttons : Button_Vectors.Vector; Evaluator : Solution_Evaluator) return Natural
   is
      Search    : Search_State_Vectors.Vector;
      Current   : Search_State;
      Seen      : Natural_Sets.Set;
      Solutions : Natural_Sets.Set;
      Result    : Natural := 0;
      Control   : Search_Control;
   begin
      Search.Append ((Value => 0, Presses => 0));
      while not Search.Is_Empty loop
         Current := Search.Last_Element;
         Search.Delete_Last;
         Control := Evaluator (Current);
         if not Seen.Contains (Current.Value) then
            if Control.Record_Seen then
               Seen.Include (Current.Value);
            end if;
            if Control.Record_Solution then
               Solutions.Include (Current.Value);
            end if;
            if Control.Continue_Search then
               for B of Buttons loop
                  Search.Append (Apply_Button (Current, B));
               end loop;
            end if;
         end if;
      end loop;
      for S of Solutions loop
         Result := Result + S;
      end loop;
      return Result;
   end Solve;

   Input_Error : exception;

   procedure Parse_Button (Text : String; Result : out Button) is
      I : Positive := Text'First;

      function Current return Character is
      begin
         return Text (I);
      end Current;

      function Try_String (Str : String) return Boolean is
      begin
         if I + Str'Length - 1 not in Text'Range then
            return False;
         end if;
         for J in 0 .. Str'Length - 1 loop
            if Str (Str'First + J) /= Text (I + J) then
               return False;
            end if;
         end loop;
         I := I + Str'Length;
         return True;
      end Try_String;

      procedure Next is
      begin
         I := I + 1;
      end Next;

      procedure Check (C : Character) is
      begin
         if Current /= C then
            raise Input_Error with "expected '" & C & "'";
         end if;
         Next;
      end Check;

      procedure Parse_Digit (D : out Digit) is
      begin
         D := To_Digit (Current);
         Next;
      end Parse_Digit;

      procedure Parse_Natural (N : out Natural) is
         D : Digit;
      begin
         N := 0;
         while Is_Digit (Current) loop
            Parse_Digit (D);
            N := N * 10 + Natural (D);
         end loop;
      end Parse_Natural;

      procedure Parse_Leading_Number is
         Leading  : Digit;
         Trailing : Digit;
      begin
         Parse_Digit (Leading);
         if Current = '-' then
            Next;
            if Current = '>' then
               Next;
               Parse_Digit (Trailing);
               Result := Button'(Op => Replace, Replace_From => Leading, Replace_To => Trailing);
            else
               raise Input_Error with "expected '>' following '-'";
            end if;
         elsif Current = ']' then
            Result := Button'(Op => Append, Append_Digit => Leading);
         else
            raise Input_Error with "expected '->' or ']' following digit";
         end if;
      end Parse_Leading_Number;

      procedure Parse_Multiply is
         N : Natural;
      begin
         Check ('*');
         Parse_Natural (N);
         Result := Button'(Op => Multiply, Multiply_By => N);
      end Parse_Multiply;

      procedure Parse_Divide is
         N : Natural;
      begin
         Check ('/');
         Parse_Natural (N);
         Result := Button'(Op => Divide, Divide_By => N);
      end Parse_Divide;

      procedure Parse_Text_Button is
      begin
         if Try_String ("bksp") then
            Result := Button'(Op => Backspace);
         elsif Try_String ("oct") then
            Result := Button'(Op => Octal);
         else
            raise Input_Error with "expected 'bksp' or 'oct'";
         end if;
      end Parse_Text_Button;

   begin
      Check ('[');
      if Is_Digit (Current) then
         Parse_Leading_Number;
      elsif Current = '*' then
         Parse_Multiply;
      elsif Current = '/' then
         Parse_Divide;
      else
         Parse_Text_Button;
      end if;
      Check (']');
   end Parse_Button;

   Input   : constant String := Read_All_Text (Ada.Command_Line.Argument (1));
   Parts   : constant String_Vector := Split (Input, Delims => " ", Keep_Empty => False);
   Buttons : Button_Vectors.Vector;
   B       : Button;
begin
   for Part of Parts loop
      Parse_Button (Part, B);
      Buttons.Append (B);
   end loop;

   Solution (Solve (Buttons, Three_Presses'Access));
   Solution (Solve (Buttons, Four_Digits'Access));
end Day05;
