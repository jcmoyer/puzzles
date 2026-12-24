with Advent.IO;                  use Advent.IO;
with Advent.Containers.String_Vectors;
with Ada.Command_Line;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Text_IO;                use Ada.Text_IO;
with Advent.Integer_Vector_Math; use Advent.Integer_Vector_Math;
with Advent.Directions;          use Advent.Directions;
with Advent.Containers.Priority_Queues;
with Ada.Containers;
with Ada.Containers.Hashed_Maps;
with Ada.Containers.Hashed_Sets;
with Advent.Containers.Linked_Deques;

procedure Day10 is
   subtype String_Vector is Advent.Containers.String_Vectors.Vector;

   package Vec2_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => Vec2);

   package Vec2_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Vec2,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   type Distance_Map is array (Positive range <>, Positive range <>) of Natural;

   type Distance_Map_Ptr is access all Distance_Map;

   package Tilemap_Vectors is new
     Ada.Containers.Indefinite_Vectors (Index_Type => Positive, Element_Type => Char_Matrix);

   function Read_Tilemaps (Filename : String) return Tilemap_Vectors.Vector is
      Lines : constant String_Vector := Read_All_Lines (Filename);
      I     : Positive := Lines.First_Index;

      Map_First, Map_Last : Natural := 0;

      Result : Tilemap_Vectors.Vector;

      procedure Append_Map is
         Rows : constant Natural := Map_Last - Map_First + 1;
         Cols : constant Natural := String'(Lines (Map_First))'Length;
         Map  : Char_Matrix (1 .. Rows, 1 .. Cols);
      begin
         for J in Map_First .. Map_Last loop
            for Col in 1 .. Cols loop
               Map (1 + J - Map_First, Col) := String'(Lines (J)) (Col);
            end loop;
         end loop;
         Result.Append (Map);
      end Append_Map;
   begin
      while I in Lines.First_Index .. Lines.Last_Index loop
         if Map_First = 0 and then String'(Lines (I))'Length > 0 then
            Map_First := I;
         end if;
         if Map_Last = 0 and then String'(Lines (I))'Length = 0 then
            Map_Last := I - 1;
            Append_Map;
            Map_First := 0;
            Map_Last := 0;
         end if;
         I := I + 1;
      end loop;
      if Map_First /= 0 and Map_Last = 0 then
         Map_Last := Lines.Last_Index;
         Append_Map;
      end if;
      return Result;
   end Read_Tilemaps;

   procedure Render_Map (M : Char_Matrix) is
   begin
      for I in M'Range (1) loop
         for J in M'Range (2) loop
            Put (Standard_Error, M (I, J));
         end loop;
         New_Line (Standard_Error);
      end loop;
   end Render_Map;

   procedure Gather_Shelters (M : Char_Matrix; V : in out Vec2_Vectors.Vector) is
   begin
      for I in M'Range (1) loop
         for J in M'Range (2) loop
            if M (I, J) = 'S' then
               V.Append (Vec2'(I, J));
            end if;
         end loop;
      end loop;
   end Gather_Shelters;

   procedure Gather_Robots (M : Char_Matrix; V : in out Vec2_Vectors.Vector) is
   begin
      for I in M'Range (1) loop
         for J in M'Range (2) loop
            if M (I, J) = '@' then
               V.Append (Vec2'(I, J));
            end if;
         end loop;
      end loop;
   end Gather_Robots;

   function Is_Pathable (C : Character) return Boolean
   is (C = '.' or else C = '@' or else C = 'S');

   No_Path : exception;

   type Pathing_Info is record
      Starts, Goals : Vec2_Vectors.Vector;
      Distances     : Distance_Map_Ptr;
   end record;

   function Build_Pathing_Info (M : Char_Matrix) return Pathing_Info is
      type Path_State is record
         Pos   : Vec2;
         Steps : Natural;
      end record;

      pragma Warnings (Off, "2 ** 64 may have been intended here");
      type Block_Index is mod 64;
      pragma Warnings (On, "2 ** 64 may have been intended here");

      package Path_State_Deques is new
        Advent.Containers.Linked_Deques (Block_Index => Block_Index, Element_Type => Path_State);

      Info : Pathing_Info;

      procedure Bfs_Goal_To_Start (Id : Positive) is
         Search  : Path_State_Deques.Deque;
         Cur     : Path_State;
         Visited : Vec2_Sets.Set;
         Found   : Boolean := False;
      begin
         Search.Push_Back (Path_State'(Pos => Info.Goals (Id), Steps => 0));
         while not Search.Empty loop
            Search.Pop_Front (Cur);
            if Element (M, Cur.Pos) = '@' then
               Info.Starts (Id) := Cur.Pos;
               Found := True;
            elsif Element (M, Cur.Pos) = 'S' then
               Info.Goals (Id) := Cur.Pos;
            end if;
            if not Visited.Contains (Cur.Pos) then
               Visited.Include (Cur.Pos);
               Info.Distances (Cur.Pos (X), Cur.Pos (Y)) := Cur.Steps;
               for D in Cardinal_Direction loop
                  if Is_Pathable (Element (M, Cur.Pos + To_Vector (D))) then
                     Search.Push_Back
                       (Path_State'(Pos => Cur.Pos + To_Vector (D), Steps => Cur.Steps + 1));
                  end if;
               end loop;
            end if;
         end loop;
         if not Found then
            raise No_Path with "no path from " & Image (Info.Goals (Id)) & " to robot";
         end if;
      end Bfs_Goal_To_Start;
   begin
      Gather_Shelters (M, Info.Goals);
      Info.Starts.Set_Length (Info.Goals.Length);

      Info.Distances := new Distance_Map (M'Range (1), M'Range (2));
      Info.Distances.all := (others => (others => Natural'Last));

      for Id in Info.Goals.First_Index .. Info.Goals.Last_Index loop
         Bfs_Goal_To_Start (Id);
      end loop;

      return Info;
   end Build_Pathing_Info;

   function Find_Min_Steps (M : Char_Matrix; Info : Pathing_Info) return Natural is
      function Max_To_Goal (A : Vec2_Vectors.Vector) return Natural is
         Result : Natural := 0;
      begin
         for I in A.First_Index .. A.Last_Index loop
            Result := Natural'Max (Result, Info.Distances (A (I) (X), A (I) (Y)));
         end loop;
         return Result;
      end Max_To_Goal;

      type Search_State is record
         Positions : Vec2_Vectors.Vector;
         Fscore    : Natural;
      end record;

      function Less_By_Fscore (A, B : Search_State) return Boolean is
      begin
         return A.Fscore < B.Fscore;
      end Less_By_Fscore;

      function Hash (A : Vec2_Vectors.Vector) return Ada.Containers.Hash_Type is
         use type Ada.Containers.Hash_Type;
         Result : Ada.Containers.Hash_Type := 0;
      begin
         for V of A loop
            Result := Result xor Hash (V);
         end loop;
         return Result;
      end Hash;

      function "=" (A, B : Vec2_Vectors.Vector) return Boolean is
         use type Ada.Containers.Count_Type;
      begin
         if A.Length /= B.Length then
            return False;
         end if;
         for I in A.First_Index .. A.Last_Index loop
            if A (I) /= B (I) then
               return False;
            end if;
         end loop;
         return True;
      end "=";

      package Pqs is new
        Advent.Containers.Priority_Queues (Element_Type => Search_State, "<" => Less_By_Fscore);

      package Step_Maps is new
        Ada.Containers.Hashed_Maps
          (Key_Type        => Vec2_Vectors.Vector,
           Element_Type    => Natural,
           Hash            => Hash,
           "="             => "=",
           Equivalent_Keys => "=");

      function Get_Or_Max (Container : Step_Maps.Map; Key : Vec2_Vectors.Vector) return Natural is
         C : constant Step_Maps.Cursor := Container.Find (Key);
      begin
         if Step_Maps.Has_Element (C) then
            return Step_Maps.Element (C);
         else
            return Natural'Last;
         end if;
      end Get_Or_Max;

      procedure Push_Next_States
        (Q : in out Pqs.Queue; S : Search_State; Scores : in out Step_Maps.Map)
      is
         Parent_Steps : constant Natural := Scores.Element (S.Positions);
         New_Steps    : constant Natural := Parent_Steps + 1;
         New_State    : Search_State;
      begin
         for D in Cardinal_Direction loop
            New_State := Search_State'(Positions => S.Positions.Copy, Fscore => 0);
            for I in New_State.Positions.First_Index .. New_State.Positions.Last_Index loop
               if Is_Pathable (Element (M, New_State.Positions (I) + To_Vector (D))) then
                  New_State.Positions (I) := New_State.Positions (I) + To_Vector (D);
               end if;
            end loop;
            New_State.Fscore := New_Steps + Max_To_Goal (New_State.Positions);

            if New_Steps < Get_Or_Max (Scores, New_State.Positions) then
               Scores.Include (New_State.Positions, New_Steps);
               Q.Enqueue (New_State);
            end if;
         end loop;
      end Push_Next_States;

      Q     : Pqs.Queue;
      Cur   : Search_State;
      Steps : Step_Maps.Map;
   begin
      Q.Enqueue
        (Search_State'(Positions => Info.Starts.Copy, Fscore => Max_To_Goal (Info.Starts)));
      Steps.Include (Info.Starts, 0);

      while Q.Length > 0 loop
         Q.Dequeue (Cur);
         if Cur.Positions = Info.Goals then
            return Steps.Element (Cur.Positions);
         end if;
         Push_Next_States (Q, Cur, Steps);
      end loop;

      return 0;
   end Find_Min_Steps;

   Tilemaps : constant Tilemap_Vectors.Vector := Read_Tilemaps (Ada.Command_Line.Argument (1));

   Single_Score : Long_Long_Integer;
   P1, P2       : Long_Long_Integer := 1;
   Info         : Pathing_Info;

begin
   for T of Tilemaps loop
      Render_Map (T);

      Info := Build_Pathing_Info (T);

      Single_Score := 0;
      for Id in Info.Starts.First_Index .. Info.Starts.Last_Index loop
         Put_Line (Standard_Error, Image (Info.Starts (Id)) & " to " & Image (Info.Goals (Id)));
         Single_Score :=
           Single_Score
           + Long_Long_Integer (Info.Distances (Info.Starts (Id) (X), Info.Starts (Id) (Y)));
      end loop;
      P1 := P1 * Single_Score;
      P2 := P2 * Long_Long_Integer (Find_Min_Steps (T, Info));
   end loop;
   Solution (P1);
   Solution (P2);
end Day10;
