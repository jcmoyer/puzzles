with Advent.IO;              use Advent.IO;
with Advent.Containers.String_Vectors;
with Ada.Command_Line;
with Ada.Characters.Latin_1; use Ada.Characters.Latin_1;
with Ada.Strings.Unbounded;  use Ada.Strings.Unbounded;

procedure Day04 is
   subtype String_Vector is Advent.Containers.String_Vectors.Vector;

   function Try_Size (Target : String; N : Positive) return Boolean is
      Solved : String (1 .. N) := (others => NUL);
      J      : Natural;
   begin
      for I in 1 .. N loop
         J := I;
         while J <= Target'Last loop
            if Target (J) = '?' then
               null;
            elsif Solved (I) = NUL then
               Solved (I) := Target (J);
            elsif Solved (I) /= NUL and then Target (J) /= Solved (I) then
               return False;
            end if;
            J := J + N;
         end loop;
      end loop;
      return True;
   end Try_Size;

   Lines  : constant String_Vector := Read_All_Lines (Ada.Command_Line.Argument (1));
   P1, P2 : Natural := 0;

   Complete_String : Unbounded_String;

begin
   for Line of Lines loop
      for I in 1 .. Line'Length loop
         if Try_Size (Line, Positive (I)) then
            P1 := P1 + Natural (I);
            exit;
         end if;
      end loop;
      Append (Complete_String, Line);
   end loop;

   declare
      S : constant String := To_String (Complete_String);
   begin
      for I in 1 .. S'Length loop
         if Try_Size (S, Positive (I)) then
            P2 := P2 + Natural (I);
            exit;
         end if;
      end loop;
   end;

   Solution (P1);
   Solution (P2);
end Day04;
