with Advent.IO;
with Ada.Command_Line;
with Ada.Strings.Fixed;      use Ada.Strings.Fixed;
with Ada.Characters.Latin_1; use Ada.Characters.Latin_1;
with Ada.Strings.Maps;       use Ada.Strings.Maps;

procedure Day02 is
   Input_Error : exception;

   type Waypoint is ('r', 'o', 'y', 'g', 'b', 'v');

   function To_Waypoint (C : Character) return Waypoint is
   begin
      --!format off
      case C is
         when 'r' => return 'r';
         when 'o' => return 'o';
         when 'y' => return 'y';
         when 'g' => return 'g';
         when 'b' => return 'b';
         when 'v' => return 'v';
         when others =>
            raise Input_Error with "unexpected character: '" & C & "'";
      end case;
      --!format on
   end To_Waypoint;

   Input : constant String :=
     Trim
       (Advent.IO.Read_All_Text (Ada.Command_Line.Argument (1)),
        To_Set (CR & LF),
        To_Set (CR & LF));

   type Distance_Map is array (Waypoint, Waypoint) of Integer;

   Distance : constant Distance_Map :=
     ((6, 1, 2, 3, 4, 5),
      (5, 6, 1, 2, 3, 4),
      (4, 5, 6, 1, 2, 3),
      (3, 4, 5, 6, 1, 2),
      (2, 3, 4, 5, 6, 1),
      (1, 2, 3, 4, 5, 6));

   type Count_Map is array (Waypoint) of Integer;

   function Pick_Max (From : Waypoint; Map : Count_Map) return Waypoint is
      Wp   : Waypoint;
      Dist : Integer := 0;
   begin
      for I in Waypoint loop
         if Map (I) > 0 and then Distance (From, I) > Dist then
            Wp := I;
            Dist := Distance (From, I);
         end if;
      end loop;
      return Wp;
   end Pick_Max;

   Part1 : Integer := 0;
   Part2 : Integer := 0;
   Cur   : Waypoint := 'r';
   Next  : Waypoint;
   Count : Count_Map := (others => 0);

begin
   for Instr of Input loop
      Next := To_Waypoint (Instr);
      Part1 := Part1 + Distance (Cur, Next);
      Cur := Next;
      Count (Next) := Count (Next) + 1;
   end loop;

   Cur := 'r';
   while (for some I in Waypoint => Count (I) > 0) loop
      Next := Pick_Max (Cur, Count);
      Part2 := Part2 + Distance (Cur, Next);
      Cur := Next;
      Count (Next) := Count (Next) - 1;
   end loop;

   Advent.IO.Solution (Part1);
   Advent.IO.Solution (Part2);
end Day02;
