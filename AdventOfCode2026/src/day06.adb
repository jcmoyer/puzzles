with Advent.Containers.String_Vectors;
with Advent.IO;                         use Advent.IO;
with Advent.Strings;                    use Advent.Strings;
with Advent.Integer_Vector_Math;        use Advent.Integer_Vector_Math;
with Ada.Command_Line;
with Ada.Containers.Hashed_Maps;
with Ada.Containers.Hashed_Sets;
with Ada.Containers;
with Ada.Containers.Vectors;
with Ada.Numerics.Elementary_Functions; use Ada.Numerics.Elementary_Functions;
with Ada.Strings;                       use Ada.Strings;
with Ada.Strings.Fixed;                 use Ada.Strings.Fixed;

procedure Day06 is
   subtype String_Vector is Advent.Containers.String_Vectors.Vector;

   type Node_Id is new Natural;
   type Edge_Array is array (Positive range <>) of Node_Id;
   --  corners = 2, edges = 3, interiors = 4
   type Edge_Count is range 0 .. 4;
   type Node_Matrix is array (Positive range <>, Positive range <>) of Node_Id;

   type Node is record
      Id    : Node_Id;
      Edges : Edge_Array (1 .. 4) := (others => 0);
      Count : Edge_Count := 0;
   end record;

   procedure Add_Edge (N : in out Node; To : Node_Id) is
   begin
      --  duplicates in input
      for E of N.Edges loop
         if E = To then
            return;
         end if;
      end loop;
      N.Count := N.Count + 1;
      N.Edges (Integer (N.Count)) := To;
   end Add_Edge;

   use type Ada.Containers.Hash_Type;
   function Hash (N : Node_Id) return Ada.Containers.Hash_Type
   is (Ada.Containers.Hash_Type (N) * 73_856_093);

   package Node_Id_Sets is new
     Ada.Containers.Hashed_Sets
       (Element_Type        => Node_Id,
        Hash                => Hash,
        Equivalent_Elements => "=",
        "="                 => "=");

   package Node_Id_Vectors is new
     Ada.Containers.Vectors (Index_Type => Positive, Element_Type => Node_Id);

   package Node_Maps is new
     Ada.Containers.Hashed_Maps
       (Key_Type        => Node_Id,
        Element_Type    => Node,
        Hash            => Hash,
        Equivalent_Keys => "=",
        "="             => "=");

   subtype Graph is Node_Maps.Map;

   procedure Add_Vertex (G : in out Graph; Id : Node_Id) is
      C        : Node_Maps.Cursor;
      Inserted : Boolean;
   begin
      G.Insert (Id, Node'(Id => Id, others => <>), C, Inserted);
   end Add_Vertex;

   procedure Add_Edge (G : in out Graph; From, To : Node_Id) is
   begin
      Add_Vertex (G, From);
      Add_Vertex (G, To);
      Add_Edge (G.Reference (From), To);
      Add_Edge (G.Reference (To), From);
   end Add_Edge;

   function Edges (G : in out Graph; From : Node_Id) return Edge_Array is
   begin
      return G (From).Edges (1 .. Natural (G (From).Count));
   end Edges;

   --  Given a corner, pick a random direction to travel in until we
   --  encounter another corner. The initial corner, all edge pieces,
   --  and the final corner are returned in the order of traversal.
   function Dfs_Corner_To_Corner
     (G : in out Graph; From : Node_Id; P_Edges, P_Corners : Node_Id_Sets.Set)
      return Node_Id_Vectors.Vector
   is
      Search : Node_Id_Vectors.Vector;
      N      : Node_Id;
      Result : Node_Id_Vectors.Vector;
      Seen   : Node_Id_Sets.Set;
   begin
      Result.Append (From);
      Search.Append (G (From).Edges (1));
      Seen.Include (From);
      while not Search.Is_Empty loop
         N := Search.Last_Element;
         Search.Delete_Last;
         if (P_Edges.Contains (N) or else P_Corners.Contains (N)) and not (Seen.Contains (N)) then
            Seen.Include (N);
            if P_Corners.Contains (N) then
               Result.Append (N);
               return Result;
            end if;
            if P_Edges.Contains (N) then
               Result.Append (N);
            end if;
            for E of Edges (G, N) loop
               Search.Append (Node_Id'(E));
            end loop;
         end if;
      end loop;
      return Result;
   end Dfs_Corner_To_Corner;

   procedure Get_Corners (G : in out Graph; Set : in out Node_Id_Sets.Set) is
   begin
      for Node of G loop
         if Node.Count = 2 then
            Set.Include (Node.Id);
         end if;
      end loop;
   end Get_Corners;

   procedure Get_Edges (G : in out Graph; Set : in out Node_Id_Sets.Set) is
   begin
      for Node of G loop
         if Node.Count = 3 then
            Set.Include (Node.Id);
         end if;
      end loop;
   end Get_Edges;

   function Layout_Grid (G : in out Graph) return Node_Matrix is
      Side       : Natural;
      P_Corners  : Node_Id_Sets.Set;
      P_Edges    : Node_Id_Sets.Set;
      Known_Edge : Node_Id_Vectors.Vector;
      Solved     : Node_Id_Sets.Set;

      procedure Solve_Row (M : in out Node_Matrix; Row : Positive) is
         Up : Node_Id;
      begin
         for Col in 1 .. Side loop
            Up := M (Row - 1, Col);
            for E of Edges (G, Up) loop
               if not Solved.Contains (E) then
                  Solved.Include (E);
                  M (Row, Col) := E;
                  exit;
               end if;
            end loop;
         end loop;
      end Solve_Row;
   begin
      --  TODO: Gross conversion, we should try to stay in the domain of integers
      Side := Natural (Sqrt (Float (G.Length)));

      Get_Corners (G, P_Corners);
      Get_Edges (G, P_Edges);

      Known_Edge :=
        Dfs_Corner_To_Corner (G, Node_Id_Sets.Element (P_Corners.First), P_Edges, P_Corners);

      declare
         Matrix : Node_Matrix (1 .. Side, 1 .. Side) := (others => (others => 0));
      begin
         for Col in 1 .. Side loop
            Matrix (1, Col) := Known_Edge (Known_Edge.First_Index + (Col - 1));
            Solved.Include (Known_Edge (Known_Edge.First_Index + (Col - 1)));
         end loop;
         for Row in 2 .. Side loop
            Solve_Row (Matrix, Row);
         end loop;
         return Matrix;
      end;
   end Layout_Grid;

   function Solve_2026 (M : Node_Matrix) return String is
      Pos_1, Pos_2, Pos_3, Pos_2026 : Vec2;
   begin
      for Row in M'Range (1) loop
         for Col in M'Range (2) loop
            if M (Row, Col) = 1 then
               Pos_1 := (Row, Col);
            elsif M (Row, Col) = 2 then
               Pos_2 := (Row, Col);
            elsif M (Row, Col) = 3 then
               Pos_3 := (Row, Col);
            elsif M (Row, Col) = 2026 then
               Pos_2026 := (Row, Col);
            end if;
         end loop;
      end loop;

      --  The light with ID 1 goes at coordinates 47,30.
      --  The light with ID 2 goes at coordinates 29,59.
      --  The light with ID 3 goes at coordinates 56,35.
      --  ID1-ID2 = 18,-29
      --  ID1-ID3 = -9,-5
      while (Pos_1 - Pos_2) /= (18, -29) and then (Pos_1 - Pos_3) /= (-9, -5) loop
         Pos_1 := Rotate_CW_90 (Pos_1);
         Pos_2 := Rotate_CW_90 (Pos_2);
         Pos_3 := Rotate_CW_90 (Pos_3);
         Pos_2026 := Rotate_CW_90 (Pos_2026);
      end loop;

      Pos_2026 := Pos_2026 + (Vec2'(47, 30) - Pos_1);

      return Trim (Pos_2026 (X)'Image, Left) & ',' & Trim (Pos_2026 (Y)'Image, Left);
   end Solve_2026;

   Lines : constant String_Vector := Read_All_Lines (Ada.Command_Line.Argument (1));
   Parts : String_Vector;
   G     : Graph;

begin
   for Line of Lines loop
      Parts := Split_Any (Line, Delims => "-,");
      for To in Parts.First_Index + 1 .. Parts.Last_Index loop
         Add_Edge (G, Node_Id'Value (Parts.First_Element), Node_Id'Value (Parts (To)));
         Add_Edge (G, Node_Id'Value (Parts (To)), Node_Id'Value (Parts.First_Element));
      end loop;
   end loop;

   declare
      M : constant Node_Matrix := Layout_Grid (G);
   begin
      --  for Row in 1 .. M'Last (1) loop
      --     for Col in 1 .. M'Last (1) loop
      --        Put (Node_Id'Image (M (Row, Col)) & "|");
      --     end loop;
      --     New_Line;
      --  end loop;
      Solution (Integer (M (1 + M'Last (1) / 2, 1 + M'Last (2) / 2)));
      Solution (Solve_2026 (M));
   end;
end Day06;
