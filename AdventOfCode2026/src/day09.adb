with Ada.Command_Line;
with Advent.IO;                  use Advent.IO;
with Advent.Integer_Vector_Math; use Advent.Integer_Vector_Math;
with Ada.Text_IO;                use Ada.Text_IO;
with Ada.Containers;             use Ada.Containers;
with Ada.Containers.Vectors;
with Advent.Directions;          use Advent.Directions;
with Ada.Containers.Hashed_Maps;
with Advent.Containers.Flat_Hash_Sets;

procedure Day09 is

   Verbose : constant Boolean := False;

   subtype S64 is Long_Long_Integer;

   package Vec2_Flat_Hash_Sets is new
     Advent.Containers.Flat_Hash_Sets (Element_Type => Vec2, Hash => Hash, "=" => "=");

   subtype Vec2_Set is Vec2_Flat_Hash_Sets.Set;

   package Vec2_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => Vec2);

   Turn_Table : constant array (Character, Direction) of Direction :=
     ('L'    => (South => East, West => North, others => <>),
      '7'    => (East => South, North => West, others => <>),
      'F'    => (West => South, North => East, others => <>),
      'J'    => (East => North, South => West, others => <>),
      '-'    => (East => East, West => West, others => <>),
      '|'    => (North => North, South => South, others => <>),
      others => (others => <>));
   pragma Unreferenced (Turn_Table);

   type Piece_Out is array (1 .. 2) of Direction;

   Out_Table : constant array (Character) of Piece_Out :=
     ('L'    => (North, East),
      '7'    => (West, South),
      'F'    => (South, East),
      'J'    => (West, North),
      '-'    => (West, East),
      '|'    => (North, South),
      others => <>);

   Out_Query : constant array (Character, Direction) of Boolean :=
     ('L'    => (North => True, East => True, others => False),
      '7'    => (West => True, South => True, others => False),
      'F'    => (East => True, South => True, others => False),
      'J'    => (North => True, West => True, others => False),
      '-'    => (West => True, East => True, others => False),
      '|'    => (North => True, South => True, others => False),
      others => (others => False));

   Score_Table : constant array (Character) of S64 :=
     ('|' => 2, '-' => 3, 'F' => 5, '7' => 7, 'L' => 11, 'J' => 13, others => 0);

   type Candidate_Array is array (Positive range <>) of Character;

   Pieces : constant Candidate_Array := ('F', 'J', 'L', '7', '|', '-');
   --  Order is important. '|' and '-' need to be last in this array
   --  so that they appear first in the main dfs. The pieces
   --  considered last will end up at the top of the stack.

   type AABB2 is record
      Min, Max : Vec2;
   end record;

   function Neighborhood (Pos : Vec2) return AABB2
   is (Min => (Pos (X) - 1, Pos (Y) - 1), Max => (Pos (X) + 1, Pos (Y) + 1));

   package AABB2_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => AABB2);

   function Bounds (M : Char_Matrix) return AABB2
   is ((Min => (M'First (1), M'First (2)), Max => (M'Last (1), M'Last (2))));

   package Matrix_Write_Maps is new
     Ada.Containers.Hashed_Maps
       (Key_Type        => Vec2,
        Element_Type    => Character,
        Hash            => Hash,
        Equivalent_Keys => "=",
        "="             => "=");

   type Char_Matrix_Ptr is access all Char_Matrix;

   --  Acts like a Char_Matrix, but holds writes in a cache so that we
   --  can "draw" over the map nondestructively.
   type Write_Buffer is record
      Writes : Matrix_Write_Maps.Map;
      Map    : Char_Matrix_Ptr;
   end record;

   function Element (B : Write_Buffer; Pos : Vec2) return Character is
      use type Matrix_Write_Maps.Cursor;
      C : constant Matrix_Write_Maps.Cursor := B.Writes.Find (Pos);
   begin
      if C = Matrix_Write_Maps.No_Element then
         return Element (B.Map.all, Pos);
      end if;
      return Matrix_Write_Maps.Element (C);
   end Element;

   procedure Write (B : in out Write_Buffer; Pos : Vec2; Val : Character) is
   begin
      B.Writes.Include (Pos, Val);
   end Write;

   procedure Flush (B : in out Write_Buffer) is
      use Matrix_Write_Maps;
      C : Matrix_Write_Maps.Cursor := B.Writes.First;
   begin
      while Has_Element (C) loop
         B.Map (Key (C) (X), Key (C) (Y)) := Element (C);
         Next (C);
      end loop;
      B.Writes.Clear;
   end Flush;

   function Copy (B : Write_Buffer) return Write_Buffer
   is (Write_Buffer'(Writes => B.Writes, Map => B.Map));

   function Bounds (B : Write_Buffer) return AABB2
   is (Bounds (B.Map.all));

   function In_Bounds (B : Write_Buffer; Pos : Vec2) return Boolean
   is (In_Bounds (B.Map.all, Pos));

   function Is_Blocked (B : Write_Buffer; Pos : Vec2) return Boolean
   is (not In_Bounds (B, Pos) or else Element (B, Pos) /= '.');

   function Is_Unconnectable (B : Write_Buffer; Pos : Vec2) return Boolean
   is (not In_Bounds (B, Pos) or else Element (B, Pos) = '#');

   function Is_Open (B : Write_Buffer; Pos : Vec2) return Boolean
   is (In_Bounds (B, Pos) and then Element (B, Pos) = '.');

   type Place_Result is (Never, Sometimes, Always);

   function Can_Place_Piece (B : Write_Buffer; Pos : Vec2; Piece : Character) return Place_Result
   is
      Match_Out    : Natural := 0;
      Not_In       : Natural := 0;
      Neighbor_Pos : Vec2;
      DIn          : Boolean;
   begin
      if Is_Blocked (B, Pos) then
         return Never;
      end if;

      for D in Cardinal_Direction loop
         Neighbor_Pos := Pos + To_Vector (D);

         DIn :=
           In_Bounds (B, Neighbor_Pos)
           and then Out_Query (Element (B, Neighbor_Pos), Opposite (D));

         if Out_Query (Piece, D) then
            if Is_Unconnectable (B, Neighbor_Pos) then
               return Never;
            elsif DIn then
               Match_Out := Match_Out + 1;
            elsif Is_Blocked (B, Neighbor_Pos) then
               return Never;
            end if;
         else
            if DIn then
               return Never;
            elsif Is_Blocked (B, Neighbor_Pos) then
               Not_In := Not_In + 1;
            end if;
         end if;
      end loop;
      if Match_Out = 2 or else Not_In = 2 then
         return Always;
      else
         return Sometimes;
      end if;
   end Can_Place_Piece;

   procedure Get_Unambiguous_Repairs (Buffer : in out Write_Buffer) is
      S : AABB2_Vectors.Vector;
      R : AABB2;
   begin
      S.Append (Bounds (Buffer));
      while not S.Is_Empty loop
         R := S.Last_Element;
         S.Delete_Last;
         for I in R.Min (X) .. R.Max (X) loop
            for J in R.Min (Y) .. R.Max (Y) loop
               for P of Pieces loop
                  if Can_Place_Piece (Buffer, (I, J), P) = Always then
                     Write (Buffer, (I, J), P);
                     S.Append (Neighborhood ((I, J)));
                  end if;
               end loop;
            end loop;
         end loop;
      end loop;
   end Get_Unambiguous_Repairs;

   procedure Render (File : File_Type; W : Write_Buffer) is
   begin
      for I in W.Map'Range (1) loop
         for J in W.Map'Range (2) loop
            --!format off
            case Element (W, (I, J)) is
               when 'F'    =>
                  Put (File, "┌");

               when '7'    =>
                  Put (File, "┐");

               when 'L'    =>
                  Put (File, "└");

               when 'J'    =>
                  Put (File, "┘");

               when '-'    =>
                  Put (File, "─");

               when '|'    =>
                  Put (File, "│");

               when '.'    =>
                  Put (File, "░");

               when '#'    =>
                  Put (File, "█");

               when others =>
                  Put (File, Element (W, (I, J)));
            end case;
            --!format on
         end loop;
         New_Line (File);
      end loop;
   end Render;

   function Count (Map : Char_Matrix; Value : Character) return Natural is
      Sum : Natural := 0;
   begin
      for I in Map'Range (1) loop
         for J in Map'Range (2) loop
            if Map (I, J) = Value then
               Sum := Sum + 1;
            end if;
         end loop;
      end loop;
      return Sum;
   end Count;

   function Is_Trace (C : Character) return Boolean
   is (Score_Table (C) /= 0);

   function Score_Map (M : Char_Matrix) return S64 is
      Result : S64 := 0;
   begin
      for I in M'Range (1) loop
         for J in M'Range (2) loop
            Result := Result + S64 (1 + (I - 1) + (J - 1) * 1000) * Score_Table (M (I, J));
         end loop;
      end loop;
      return Result;
   end Score_Map;

   type Vec2_Pair is array (1 .. 2) of Vec2;

   procedure Symmetric_Difference (Target : in out Vec2_Pair; Source : Vec2_Pair) is
   begin
      if Target (1) = Source (1) then
         Target (1) := Source (2);
      elsif Target (2) = Source (1) then
         Target (2) := Source (2);
      elsif Target (1) = Source (2) then
         Target (1) := Source (1);
      elsif Target (2) = Source (2) then
         Target (2) := Source (1);
      else
         raise Program_Error with "more than 3 distinct values";
      end if;
   end Symmetric_Difference;

   procedure Replace (Target : in out Vec2_Pair; Replace : Vec2; Replacement : Vec2) is
   begin
      if Target (1) = Replace then
         Target (1) := Replacement;
      elsif Target (2) = Replace then
         Target (2) := Replacement;
      end if;
   end Replace;

   type Trace_Island is record
      Traces : Vec2_Set;
      --  List of traces in the island. The points are guaranteed to
      --  be contiguous and adjacent to Openings.

      Openings : Vec2_Pair;
      --  This pair acts as a set. It is a singleton when both
      --  elements are equal.
   end record;

   function Has_Opening (Island : Trace_Island; Where : Vec2) return Boolean
   is (Island.Openings (1) = Where or else Island.Openings (2) = Where);

   function Has_Single_Opening (Island : Trace_Island) return Boolean
   is (Island.Openings (1) = Island.Openings (2));

   type Island_Id is new Positive;

   package Trace_Island_Vectors is new
     Ada.Containers.Vectors (Index_Type => Island_Id, Element_Type => Trace_Island);

   subtype Island_Vector is Trace_Island_Vectors.Vector;

   type Join_Result is (Cycle, Yes, No);

   function Position_Joins_Islands
     (Islands : Island_Vector; V : Vec2; A, B : out Island_Id) return Join_Result is
   begin
      for I in Islands.First_Index .. Islands.Last_Index loop
         if Has_Opening (Islands (I), V) then
            if Has_Single_Opening (Islands (I)) then
               A := I;
               B := I;
               return Cycle;
            end if;
            for J in I + 1 .. Islands.Last_Index loop
               if Has_Opening (Islands (J), V) then
                  A := I;
                  B := J;
                  return Yes;
               end if;
            end loop;
         end if;
      end loop;
      return No;
   end Position_Joins_Islands;

   procedure Join_Islands (Islands : in out Island_Vector; V : Vec2; Target, Source : Island_Id) is
   begin
      pragma Assert (not Has_Single_Opening (Islands (Target)));
      pragma Assert (not Has_Single_Opening (Islands (Source)));
      pragma Assert (Has_Opening (Islands (Target), V));
      pragma Assert (Has_Opening (Islands (Source), V));
      pragma Assert (Target /= Source);
      Islands (Target).Traces.Include (V);
      Islands (Target).Traces.Union (Islands (Source).Traces);
      Symmetric_Difference (Islands (Target).Openings, Islands (Source).Openings);
      Islands.Delete (Source);
   end Join_Islands;

   procedure Grow_Island
     (Islands : in out Island_Vector; Id : Island_Id; V : Vec2; New_Opening : Vec2) is
   begin
      pragma Assert (Has_Opening (Islands (Id), V));
      Replace (Islands (Id).Openings, Replace => V, Replacement => New_Opening);
      Islands (Id).Traces.Include (V);
   end Grow_Island;

   function Opposite_Opening (Islands : Island_Vector; Id : Island_Id; Opening : Vec2) return Vec2
   is
   begin
      pragma Assert (Has_Opening (Islands (Id), Opening));
      if Islands (Id).Openings (1) = Opening then
         return Islands (Id).Openings (2);
      else
         return Islands (Id).Openings (1);
      end if;
   end Opposite_Opening;

   function Hash (Id : Island_Id) return Hash_Type
   is (Hash_Type (Id) * 73_856_093);

   package Island_Id_Sets is new
     Advent.Containers.Flat_Hash_Sets (Element_Type => Island_Id, Hash => Hash, "=" => "=");

   procedure Find_Islands_With_Opening
     (Islands : Island_Vector; Opening : Vec2; Ids : in out Island_Id_Sets.Set) is
   begin
      Ids.Clear;
      for I in Islands.First_Index .. Islands.Last_Index loop
         if Has_Opening (Islands (I), Opening) then
            Ids.Include (I);
         end if;
      end loop;
   end Find_Islands_With_Opening;

   procedure Gather_Trace_Islands (Buffer : Write_Buffer; Islands : out Island_Vector) is
      Visited  : Vec2_Set;
      Frontier : Vec2_Vectors.Vector;

      procedure Walk (Init_Pos : Vec2) is
         Island  : Trace_Island;
         Pos     : Vec2;
         Opening : Positive := 1;
      begin
         Frontier.Clear;
         Visited.Include (Init_Pos);
         Island.Traces.Include (Init_Pos);
         for D of Out_Table (Element (Buffer, Init_Pos)) loop
            Frontier.Append (Init_Pos + To_Vector (D));
         end loop;
         while not Frontier.Is_Empty loop
            Pos := Frontier.Last_Element;
            Frontier.Delete_Last;
            if not Visited.Contains (Pos) and then Is_Trace (Element (Buffer, Pos)) then
               Visited.Include (Pos);
               Island.Traces.Include (Pos);
               for D of Out_Table (Element (Buffer, Pos)) loop
                  Frontier.Append (Pos + To_Vector (D));
               end loop;
            elsif Element (Buffer, Pos) = '.' then
               Island.Openings (Opening) := Pos;
               Opening := Opening + 1;
            end if;
         end loop;
         Islands.Append (Island);
      end Walk;

      B : constant AABB2 := Bounds (Buffer);
      V : Vec2;
   begin
      Islands.Clear;
      for I in B.Min (X) .. B.Max (X) loop
         for J in B.Min (Y) .. B.Max (Y) loop
            V := (I, J);
            if Is_Trace (Element (Buffer, V)) then
               if not Visited.Contains (V) then
                  Walk (V);
               end if;
            end if;
         end loop;
      end loop;
   end Gather_Trace_Islands;

   procedure Print_Islands (Islands : Island_Vector) is
   begin
      for I of Islands loop
         Put_Line (Standard_Error, "Size " & I.Traces.Length'Image);
         for P of I.Traces loop
            Put_Line (Standard_Error, "  P " & Image (P));
         end loop;
         for P of I.Openings loop
            Put_Line (Standard_Error, "  O " & Image (P));
         end loop;
      end loop;
   end Print_Islands;
   pragma Unreferenced (Print_Islands);

   procedure Get_All_Repairs (Buffer : in out Write_Buffer) is
      type State is record
         Islands : Island_Vector;
         Buffer  : Write_Buffer;
      end record;

      function Copy (S : State) return State is
      begin
         return State'(Islands => S.Islands.Copy, Buffer => Copy (S.Buffer));
      end Copy;

      package State_Vectors is new
        Ada.Containers.Vectors (Index_Type => Positive, Element_Type => State);

      function Resolve_Obvious_Loops (S : in out State) return Natural is
         Candidate_Count : Natural := 0;
         Candidate_Piece : Character;
         Candidate_Out   : Direction;
         Outward         : Direction;
         Repairs         : Natural := 0;
         Exclude         : Boolean := False;
         Any_Changed     : Boolean := True;
         Openings        : Vec2_Pair;
      begin
         while Any_Changed loop
            Any_Changed := False;
            Full_Scan : for I in S.Islands.First_Index .. S.Islands.Last_Index loop
               --  avoid tamper check
               Openings := S.Islands (I).Openings;
               for O of Openings loop
                  Candidate_Count := 0;
                  for P of Pieces loop
                     if Can_Place_Piece (S.Buffer, O, P) = Sometimes then
                        Exclude := False;
                        for D of Out_Table (P) loop
                           if Has_Opening (S.Islands (I), O + To_Vector (D)) then
                              Exclude := True;
                           end if;
                           if not S.Islands (I).Traces.Contains (O + To_Vector (D)) then
                              Outward := D;
                           end if;
                        end loop;
                        if not Exclude then
                           Candidate_Count := Candidate_Count + 1;
                           Candidate_Piece := P;
                           Candidate_Out := Outward;
                        end if;
                     end if;
                  end loop;
                  if Candidate_Count = 1 then
                     Write (S.Buffer, O, Candidate_Piece);
                     Grow_Island (S.Islands, I, O, O + To_Vector (Candidate_Out));
                     Repairs := Repairs + 1;
                     Any_Changed := True;
                     exit Full_Scan;
                  end if;
               end loop;
            end loop Full_Scan;
         end loop;
         return Repairs;
      end Resolve_Obvious_Loops;

      function Resolve_Joinable_Islands (S : in out State) return Natural is
         Any_Changed : Boolean := True;
         A, B        : Island_Id;
         Repairs     : Natural := 0;
         Openings    : Vec2_Pair;
         I           : Island_Id;
      begin
         while Any_Changed loop
            Any_Changed := False;
            I := S.Islands.First_Index;
            while I <= S.Islands.Last_Index loop
               --  avoid tamper check
               Openings := S.Islands (I).Openings;
               for O of Openings loop
                  if Position_Joins_Islands (S.Islands, O, A, B) = Yes then
                     for P of Pieces loop
                        if Can_Place_Piece (S.Buffer, O, P) = Always then
                           Write (S.Buffer, O, P);
                           Join_Islands (S.Islands, O, A, B);
                           --  adjust index so we don't have to rescan
                           --  from the start - that makes this step
                           --  very expensive
                           if B < A then
                              I := I - 1;
                           end if;
                           Any_Changed := True;
                           Repairs := Repairs + 1;
                        end if;
                     end loop;
                  end if;
               end loop;
               I := I + 1;
            end loop;
         end loop;
         return Repairs;
      end Resolve_Joinable_Islands;

      function Resolve_Unambiguous_Growth (S : in out State) return Natural is
         Any_Changed : Boolean := True;
         A, B        : Island_Id;
         Openings    : Vec2_Pair;
         Repairs     : Natural := 0;
      begin
         while Any_Changed loop
            Any_Changed := False;
            for I in S.Islands.First_Index .. S.Islands.Last_Index loop
               --  avoid tamper check
               Openings := S.Islands (I).Openings;
               Process_Openings : for O of Openings loop
                  if Position_Joins_Islands (S.Islands, O, A, B) = No then
                     for P of Pieces loop
                        if Can_Place_Piece (S.Buffer, O, P) = Always then
                           for D of Out_Table (P) loop
                              if not S.Islands (I).Traces.Contains (O + To_Vector (D)) then
                                 Grow_Island (S.Islands, I, O, O + To_Vector (D));
                                 Write (S.Buffer, O, P);
                                 Repairs := Repairs + 1;
                                 Any_Changed := True;
                                 --  avoid tamper check
                                 Openings := S.Islands (I).Openings;
                                 exit Process_Openings;
                              end if;
                           end loop;
                        end if;
                     end loop;
                  end if;
               end loop Process_Openings;
            end loop;
         end loop;
         return Repairs;
      end Resolve_Unambiguous_Growth;

      type Opening_Search_Result is record
         Island  : Island_Id;
         Opening : Vec2;
      end record;

      function Hash (R : Opening_Search_Result) return Hash_Type
      is (Hash (R.Island) xor Hash (R.Opening));

      package Opening_Search_Result_Sets is new
        Advent.Containers.Flat_Hash_Sets
          (Element_Type => Opening_Search_Result,
           Hash         => Hash,
           "="          => "=");

      procedure Dfs_Openings
        (S        : State;
         Init_Pos : Vec2;
         Visited  : in out Vec2_Set;
         Openings : out Opening_Search_Result_Sets.Set)
      is
         Frontier : Vec2_Vectors.Vector;
         V        : Vec2;
         Ids      : Island_Id_Sets.Set;
      begin
         Openings.Clear;
         Frontier.Append (Init_Pos);
         while not Frontier.Is_Empty loop
            V := Frontier.Last_Element;
            Frontier.Delete_Last;
            Visited.Include (V);
            if Is_Open (S.Buffer, V) then
               Find_Islands_With_Opening (S.Islands, V, Ids);
               for Id of Ids loop
                  Openings.Include ((Id, V));
               end loop;
               for D in Cardinal_Direction loop
                  if not Visited.Contains (V + To_Vector (D)) then
                     Frontier.Append (V + To_Vector (D));
                  end if;
               end loop;
            end if;
         end loop;
      end Dfs_Openings;

      function Any_Unreachable_Islands (S : State) return Boolean is
         Reachable : Island_Id_Sets.Set;
         Search    : Vec2_Vectors.Vector;
         Pos       : Vec2;
         Openings  : Opening_Search_Result_Sets.Set;
         Visited   : Vec2_Set;
      begin
         Reachable.Include (1);
         Search.Append (S.Islands (1).Openings (1));
         Search.Append (S.Islands (1).Openings (2));
         while not Search.Is_Empty loop
            Pos := Search.Last_Element;
            Search.Delete_Last;
            Dfs_Openings (S, Pos, Visited, Openings);
            for O of Openings loop
               if not Reachable.Contains (O.Island) then
                  Reachable.Include (O.Island);
                  Search.Append (Opposite_Opening (S.Islands, O.Island, O.Opening));
               end if;
            end loop;
         end loop;
         return Reachable.Length /= Natural (S.Islands.Length);
      end Any_Unreachable_Islands;

      function Any_Enclosed_Damaged_Traces (S : State) return Boolean is
         Openings : Opening_Search_Result_Sets.Set;
         Visited  : Vec2_Set;
         V        : Vec2;
      begin
         for I in S.Buffer.Map'Range (1) loop
            for J in S.Buffer.Map'Range (2) loop
               V := (I, J);
               if not Visited.Contains (V) and then Is_Open (S.Buffer, V) then
                  Dfs_Openings (S, V, Visited, Openings);
                  if Openings.Length = 0 then
                     return True;
                  end if;
               end if;
            end loop;
         end loop;
         return False;
      end Any_Enclosed_Damaged_Traces;

      Frontier : State_Vectors.Vector;
      Cur      : State := (Buffer => Buffer, Islands => <>);
      Iters    : Natural := 0;

      V      : Vec2;
      IA, IB : Island_Id;

      Best : Natural := 0;

      Map_Path_Length : constant Natural :=
        Buffer.Map'Length (1) * Buffer.Map'Length (2) - Count (Buffer.Map.all, '#');
   begin
      Gather_Trace_Islands (Cur.Buffer, Cur.Islands);
      Frontier.Append (Copy (Cur));
      while not Frontier.Is_Empty loop
         Cur := Frontier.Last_Element;
         Frontier.Delete_Last;

         if Cur.Islands (1).Traces.Length > Best then
            Best := Natural'Max (Best, Cur.Islands (1).Traces.Length);
         end if;

         if Verbose then
            Iters := Iters + 1;
            if Iters = 10 then
               Put_Line
                 (Standard_Error,
                  "Circuit length: "
                  & Cur.Islands (1).Traces.Length'Image
                  & "; best: "
                  & Best'Image
                  & "; states: "
                  & Frontier.Length'Image);
               Iters := 0;
            end if;
         end if;

         declare
            R0, R1, R2 : Natural;
         begin
            loop
               R0 := Resolve_Obvious_Loops (Cur);
               R1 := Resolve_Joinable_Islands (Cur);
               R2 := Resolve_Unambiguous_Growth (Cur);
               if Verbose then
                  Put_Line (Standard_Error, "Loop repairs:  " & R0'Image);
                  Put_Line (Standard_Error, "Island merges: " & R1'Image);
                  Put_Line (Standard_Error, "Island growth: " & R2'Image);
               end if;
               exit when R0 + R1 + R2 = 0;
            end loop;
         end;

         --  we placed all the unambiguous pieces, now fork the state
         --  with the ambiguous pieces at a random island opening
         V := Cur.Islands (1).Openings (1);
         for P of Pieces loop
            if Can_Place_Piece (Cur.Buffer, V, P) /= Never then
               case Position_Joins_Islands (Cur.Islands, V, IA, IB) is
                  when Yes   =>
                     --  joins were resolved by Resolve_Joinable_Islands
                     raise Program_Error
                       with "islands should have been joined before forking state";

                  when No    =>
                     declare
                        New_State : State := Copy (Cur);
                     begin
                        --  find the direction that would expand outwards
                        for D of Out_Table (P) loop
                           if not Cur.Islands (1).Traces.Contains (V + To_Vector (D)) then
                              Grow_Island (New_State.Islands, 1, V, V + To_Vector (D));
                              exit;
                           end if;
                        end loop;
                        Write (New_State.Buffer, V, P);

                        if not Any_Unreachable_Islands (New_State)
                          and then not Any_Enclosed_Damaged_Traces (New_State)
                        then
                           Frontier.Append (New_State);
                        end if;
                     end;

                  when Cycle =>
                     if Cur.Islands (1).Traces.Length = Map_Path_Length - 1 then
                        Write (Cur.Buffer, V, P);
                        Buffer := Cur.Buffer;
                        return;
                     else
                        --  TODO not necessarily an error, we could
                        --  drop the state. but could this happen for
                        --  some inputs?
                        raise Program_Error
                          with "cycles should have been prevented before forking state";
                     end if;
               end case;
            end if;
         end loop;
      end loop;
      raise Program_Error with "no solution";
   end Get_All_Repairs;

   Map    : aliased Char_Matrix := Read_Tilemap (Ada.Command_Line.Argument (1));
   Buffer : Write_Buffer := (Map => Map'Access, others => <>);
begin
   Get_Unambiguous_Repairs (Buffer);
   Flush (Buffer);
   Render (Standard_Error, Buffer);
   Solution (Score_Map (Map));

   Get_All_Repairs (Buffer);
   Flush (Buffer);
   Render (Standard_Error, Buffer);
   Solution (Score_Map (Map));
end Day09;
