with Advent.Directions;          use Advent.Directions;
with Advent.IO;                  use Advent.IO;
with Advent.Containers.String_Vectors;
with Advent.Strings;             use Advent.Strings;
with Advent.Containers.Linked_Deques;
with Advent.Integer_Vector_Math; use Advent.Integer_Vector_Math;
with Ada.Command_Line;
with Ada.Containers.Indefinite_Vectors;
with Ada.Text_IO;                use Ada.Text_IO;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Hashed_Sets;

procedure Day12 is
   subtype String_Vector is Advent.Containers.String_Vectors.Vector;
   subtype S64 is Long_Long_Integer;
   type Room_Id is new Positive;
   type Level_Type is range 0 .. 9;

   package Map_Vectors is new
     Ada.Containers.Indefinite_Vectors (Index_Type => Room_Id, Element_Type => Char_Matrix);

   package Room_Maps is new
     Ada.Containers.Ordered_Maps (Key_Type => Character, Element_Type => Room_Id);

   package Vec2_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Vec2,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   type Bfs_State is record
      Distance : S64;
      Position : Vec2;
      --  only used by recursive bfs
      Side     : Direction;
   end record;

   pragma Warnings (Off, "2 ** 64 may have been intended here");
   type Queue_Index is mod 64;
   pragma Warnings (On, "2 ** 64 may have been intended here");

   package Bfs_Queues is new
     Advent.Containers.Linked_Deques (Block_Index => Queue_Index, Element_Type => Bfs_State);

   type Side_Distances is array (Cardinal_Direction, Cardinal_Direction) of S64;

   Empty_Distances : constant Side_Distances := (others => (others => -1));

   package Distance_Maps is new
     Ada.Containers.Ordered_Maps (Key_Type => Room_Id, Element_Type => Side_Distances);

   --  indexed by recursion level with 0 being mundane, 1 being first recursive room
   --  1 builds on distances in 0; 2 on 1, etc...
   type Property_Array is array (Level_Type) of Distance_Maps.Map;

   Recursive_Rooms : Map_Vectors.Vector;
   Mundane_Rooms   : Map_Vectors.Vector;
   Rooms_By_Name   : Room_Maps.Map;
   Room_Size       : Natural;
   Door_Index      : Natural;
   Room_Properties : Property_Array;

   function Is_Walkable (C : Character) return Boolean
   is (C = '.');

   function Is_Walkable_Position (M : Char_Matrix; Position : Vec2) return Boolean
   is (In_Bounds (M, Position) and then Is_Walkable (Element (M, Position)));

   function Bfs_Mundane (M : Char_Matrix; Start, Goal : Vec2) return S64 is
      Q : Bfs_Queues.Deque;
      S : Bfs_State;
      V : Vec2_Sets.Set;
   begin
      Q.Push_Back (Bfs_State'(Distance => 0, Position => Start, Side => <>));
      while not Q.Empty loop
         Q.Pop_Front (S);
         if S.Position = Goal then
            --  we add 1 because it takes one more step to reach the
            --  adjacent room. Note this means we need to subtract 1
            --  at the end since the puzzle asks to reach the
            --  rightmost column NOT exit the last room.
            return S.Distance + 1;
         end if;
         if not V.Contains (S.Position) then
            V.Include (S.Position);

            for D in Cardinal_Direction loop
               if Is_Walkable_Position (M, S.Position + To_Vector (D)) then
                  Q.Push_Back
                    (Bfs_State'
                       (Distance => S.Distance + 1,
                        Position => S.Position + To_Vector (D),
                        Side     => <>));
               end if;
            end loop;
         end if;
      end loop;
      return -1;
   end Bfs_Mundane;

   procedure Analyze_Mundane (Room : Room_Id) is
      Doors     : constant array (Cardinal_Direction) of Vec2 :=
        (West  => (Door_Index, 1),
         East  => (Door_Index, Room_Size),
         North => (1, Door_Index),
         South => (Room_Size, Door_Index));
      Distances : Side_Distances := Empty_Distances;
      Distance  : S64;
   begin
      for A in Cardinal_Direction loop
         for B in Cardinal_Direction'Succ (A) .. Cardinal_Direction'Last loop
            Distance := Bfs_Mundane (Mundane_Rooms (Room), Doors (A), Doors (B));
            Distances (A, B) := Distance;
            Distances (B, A) := Distance;
         end loop;
      end loop;
      Room_Properties (0).Include (Room, Distances);
   end Analyze_Mundane;

   function To_Room_Side (V : Vec2) return Direction is
   begin
      if V (X) = 1 then
         return North;
      elsif V (X) = Room_Size then
         return South;
      elsif V (Y) = 1 then
         return West;
      elsif V (Y) = Room_Size then
         return East;
      else
         raise Program_Error with "vector not along edge of room";
      end if;
   end To_Room_Side;

   function Bfs_Recursive (Room : Room_Id; Start, Goal : Vec2; Level : Level_Type) return S64 is
      M : constant Char_Matrix := Recursive_Rooms (Room);
      Q : Bfs_Queues.Deque;
      S : Bfs_State;
      V : Vec2_Sets.Set;

      Distance_To_Side : S64;
   begin
      Q.Push_Back (Bfs_State'(Distance => 0, Position => Start, Side => To_Room_Side (Start)));
      while not Q.Empty loop
         Q.Pop_Front (S);
         if S.Position = Goal then
            --  we arrived at the exit room, but we still need to
            --  finish crossing the room
            Distance_To_Side :=
              Room_Properties (Level - 1) (Rooms_By_Name.Element (Element (M, S.Position)))
                (S.Side, To_Room_Side (Goal));
            return S.Distance + Distance_To_Side;
         end if;
         if not V.Contains (S.Position) then
            V.Include (S.Position);
            for D in Cardinal_Direction loop
               if In_Bounds (M, S.Position + To_Vector (D)) then
                  Distance_To_Side :=
                    Room_Properties (Level - 1) (Rooms_By_Name.Element (Element (M, S.Position)))
                      (S.Side, D);
                  if Distance_To_Side /= -1 then
                     Q.Push_Back
                       (Bfs_State'
                          (Distance => S.Distance + Distance_To_Side,
                           Position => S.Position + To_Vector (D),
                           --  side flips here because when we enter the
                           --  new room - say we exited from the north
                           --  edge of a room - we will end up on the
                           --  south edge in the new room
                           Side     => Opposite (D)));
                  end if;
               end if;
            end loop;
         end if;
      end loop;
      return -1;
   end Bfs_Recursive;

   procedure Analyze_Recursive (Room : Room_Id; Level : Level_Type) is
      Doors     : constant array (Cardinal_Direction) of Vec2 :=
        (West  => (Door_Index, 1),
         East  => (Door_Index, Room_Size),
         North => (1, Door_Index),
         South => (Room_Size, Door_Index));
      Distances : Side_Distances := (others => (others => -1));
      Distance  : S64;
   begin
      for A in Cardinal_Direction loop
         for B in Cardinal_Direction'Succ (A) .. Cardinal_Direction'Last loop
            Distance := Bfs_Recursive (Room, Doors (A), Doors (B), Level);
            Distances (A, B) := Distance;
            Distances (B, A) := Distance;
         end loop;
      end loop;
      Room_Properties (Level).Include (Room, Distances);
   end Analyze_Recursive;

   procedure Render_Map (M : Char_Matrix) is
   begin
      for I in M'Range (1) loop
         for J in M'Range (2) loop
            Put (Standard_Error, M (I, J));
         end loop;
         New_Line (Standard_Error);
      end loop;
      New_Line (Standard_Error);
   end Render_Map;

   procedure Load_Maps (Filename : String) is
      Lines : constant String_Vector := Read_All_Lines (Filename);
      Parts : String_Vector;
      I     : Positive := Lines.First_Index;

      procedure Append_Room (Map_First, Map_Last : Positive; Where : in out Map_Vectors.Vector) is
         Rows : constant Natural := Map_Last - Map_First + 1;
         Cols : constant Natural := String'(Lines (Map_First))'Length;
         Map  : Char_Matrix (1 .. Rows, 1 .. Cols) := (others => (others => '#'));
      begin
         for I in Map'Range (1) loop
            for J in Map'Range (2) loop
               Map (I, J) := Lines (Map_First + I - 1) (J);
            end loop;
         end loop;
         Where.Append (Map);
      end Append_Room;

      procedure Read_And_Append_Room (Where : in out Map_Vectors.Vector) is
         Map_First, Map_Last : Positive;
      begin
         Map_First := I;
         Map_Last := I;
         while I <= Lines.Last_Index and then String'(Lines (I))'Length > 0 loop
            Map_Last := I;
            I := I + 1;
         end loop;
         Append_Room (Map_First, Map_Last, Where);
      end Read_And_Append_Room;
   begin
      while I <= Lines.Last_Index loop
         if Starts_With (Lines (I), "Room") then
            Parts := Split_Any (Lines (I), ": """, Keep_Empty => False);
            Put_Line (Standard_Error, "Map " & Parts.Last_Element);

            I := I + 2;
            Read_And_Append_Room (Recursive_Rooms);
            Render_Map (Recursive_Rooms.Last_Element);

            I := I + 1;
            Read_And_Append_Room (Mundane_Rooms);
            Render_Map (Mundane_Rooms.Last_Element);

            I := I + 2;
            Rooms_By_Name.Include
              (Parts.Last_Element (Parts.Last_Element'First), Recursive_Rooms.Last_Index);
         end if;
      end loop;
   end Load_Maps;

begin
   Load_Maps (Ada.Command_Line.Argument (1));
   Room_Size := Char_Matrix'(Mundane_Rooms (Rooms_By_Name.First_Element))'Length (1);
   Door_Index := 1 + Room_Size / 2;
   Put_Line (Standard_Error, "Room size " & Room_Size'Image);
   Put_Line (Standard_Error, "Door index " & Door_Index'Image);

   for Id in Mundane_Rooms.First_Index .. Mundane_Rooms.Last_Index loop
      Analyze_Mundane (Id);
   end loop;

   for Level in Level_Type range 1 .. 9 loop
      for Id in Mundane_Rooms.First_Index .. Mundane_Rooms.Last_Index loop
         Analyze_Recursive (Id, Level);
      end loop;
   end loop;

   Solution (Room_Properties (9) (Rooms_By_Name ('T')) (East, West) - 1);
end Day12;
