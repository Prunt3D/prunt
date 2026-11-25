--  Part of the Prunt Motion Controller
--
--  Copyright (C) 2026 Liam Powell (liam@prunt3d.com)
--
--  Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
--  documentation files (the "Software"), to deal in the Software without restriction, including without limitation the
--  rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to
--  permit persons to whom the Software is furnished to do so, subject to the following conditions:
--
--  The above copyright notice and this permission notice (including the next paragraph) shall be included in all
--  copies or substantial portions of the Software.
--
--  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO
--  THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
--  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
--  TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
--  SOFTWARE.
--------------------------------------------------

with Ada.Strings.Fixed;

package body Prunt.Print_Time_Estimates is

   function Capacity_For (Bytes : Long_Long_Integer) return Storage_Capacity is
      Count : constant Long_Long_Integer := Bytes / Bytes_Per_Knot;
   begin
      if Count <= Long_Long_Integer (Storage_Capacity'First) then
         return Storage_Capacity'First;
      elsif Count >= Long_Long_Integer (Storage_Capacity'Last) then
         return Storage_Capacity'Last;
      else
         return Storage_Capacity (Count);
      end if;
   end Capacity_For;

   function Merge_Reasons (Left, Right : Reason_Tag) return Reason_Tag
   is (if Left = No_Reason then Right elsif Right = No_Reason or else Left = Right then Left else Several_Reasons);

   function Has_Waits_On_Each_Line (This : Timeline; Point : Knot_Index; Waits : Event_Count) return Boolean
   is ((This.Spread (Point) or else This.Lines (Point) - This.Lines (This.Prev (Point)) = 1)
       and then This.Waits (Point) mod Waits = 0
       and then This.Waits (Point) / Waits = Event_Count (This.Lines (Point) - This.Lines (This.Prev (Point))))
   with Pre => This.Prev (Point) /= No_Knot and then Waits > 0;
   --  Return whether the span that ends at Point, which must have a point before it, holds Waits waits on each of its
   --  lines. A span that holds all of its waits at its last line does so only if it is one line long.

   --  Min-heap of mergeable points, ordered by Costs.

   procedure Heap_Swap (This : in out Timeline; I, J : Knot_Index);
   procedure Sift_Up (This : in out Timeline; Position : Knot_Index);
   procedure Sift_Down (This : in out Timeline; Position : Knot_Index);
   procedure Heap_Insert (This : in out Timeline; Point : Knot_Index);
   procedure Heap_Remove (This : in out Timeline; Point : Knot_Index);

   procedure Heap_Swap (This : in out Timeline; I, J : Knot_Index) is
      Left  : constant Knot_Index := This.Heap (I);
      Right : constant Knot_Index := This.Heap (J);
   begin
      This.Heap (I) := Right;
      This.Heap (J) := Left;
      This.Heap_Positions (Right) := I;
      This.Heap_Positions (Left) := J;
   end Heap_Swap;

   procedure Sift_Up (This : in out Timeline; Position : Knot_Index) is
      I : Knot_Index := Position;
   begin
      while I > 1 and then This.Costs (This.Heap (I)) < This.Costs (This.Heap (I / 2)) loop
         Heap_Swap (This, I, I / 2);
         I := I / 2;
      end loop;
   end Sift_Up;

   procedure Sift_Down (This : in out Timeline; Position : Knot_Index) is
      I        : Knot_Index := Position;
      Smallest : Knot_Index;
   begin
      loop
         Smallest := I;
         if 2 * I <= This.Heap_Size and then This.Costs (This.Heap (2 * I)) < This.Costs (This.Heap (Smallest)) then
            Smallest := 2 * I;
         end if;
         if 2 * I + 1 <= This.Heap_Size and then This.Costs (This.Heap (2 * I + 1)) < This.Costs (This.Heap (Smallest))
         then
            Smallest := 2 * I + 1;
         end if;
         exit when Smallest = I;
         Heap_Swap (This, I, Smallest);
         I := Smallest;
      end loop;
   end Sift_Down;

   procedure Heap_Insert (This : in out Timeline; Point : Knot_Index) is
   begin
      This.Heap_Size := @ + 1;
      This.Heap (This.Heap_Size) := Point;
      This.Heap_Positions (Point) := This.Heap_Size;
      Sift_Up (This, This.Heap_Size);
   end Heap_Insert;

   procedure Heap_Remove (This : in out Timeline; Point : Knot_Index) is
      Position : constant Knot_Index := This.Heap_Positions (Point);
      Last     : constant Knot_Index := This.Heap (This.Heap_Size);
   begin
      This.Heap (Position) := Last;
      This.Heap_Positions (Last) := Position;
      This.Heap_Size := @ - 1;
      This.Heap_Positions (Point) := 0;
      if Position <= This.Heap_Size then
         Sift_Up (This, Position);
         Sift_Down (This, This.Heap_Positions (Last));
      end if;
   end Heap_Remove;

   --  Costs and merging.

   function Raw_Cost (This : Timeline; Point : Knot_Index) return Time;
   --  The error that removing Point, which must have a point on each side, makes: the time error of interpolating
   --  between its neighbours at its line and, if it holds unknown waits, how far in time they move.

   function Raw_Cost (This : Timeline; Point : Knot_Index) return Time is
      Before       : constant Knot_Index := This.Prev (Point);
      After        : constant Knot_Index := This.Next (Point);
      Fraction     : constant Dimensionless :=
        Dimensionless (This.Lines (Point) - This.Lines (Before))
        / Dimensionless (This.Lines (After) - This.Lines (Before));
      Interpolated : constant Time := This.Times (Before) + (This.Times (After) - This.Times (Before)) * Fraction;
      Cost         : Time := abs (This.Times (Point) - Interpolated);
   begin
      if This.Waits (Point) > 0 then
         Cost := Time'Max (Cost, This.Times (After) - This.Times (Point));
      end if;
      return Cost;
   end Raw_Cost;

   procedure Update_Cost (This : in out Timeline; Point : Knot_Index);
   --  Put Point in the heap with its current cost if it can be merged, or take it out if it can not.

   procedure Update_Cost (This : in out Timeline; Point : Knot_Index) is
   begin
      if Point = No_Knot then
         return;
      elsif This.Prev (Point) = No_Knot or else This.Next (Point) = No_Knot then
         if This.Heap_Positions (Point) /= 0 then
            Heap_Remove (This, Point);
         end if;
         return;
      end if;

      declare
         Elapsed : constant Time :=
           Time'Max (0.0 * s, This.Times (Point) - This.Curves (This.Owners (Point)).Reference);
      begin
         This.Costs (Point) := Raw_Cost (This, Point) / s * (Near_Term_Horizon / (Near_Term_Horizon + Elapsed));
      end;

      if This.Heap_Positions (Point) = 0 then
         Heap_Insert (This, Point);
      else
         Sift_Up (This, This.Heap_Positions (Point));
         Sift_Down (This, This.Heap_Positions (Point));
      end if;
   end Update_Cost;

   procedure Free (This : in out Timeline; Point : Knot_Index);
   --  Return Point, which must be out of the heap and unlinked, to the free list.

   procedure Free (This : in out Timeline; Point : Knot_Index) is
   begin
      This.Next (Point) := This.Free_List;
      This.Free_List := Point;
      This.Used := @ - 1;
   end Free;

   procedure Merge_Into_Next (This : in out Timeline; Point : Knot_Index);
   --  Remove Point, which must have a point on each side, and extend the span of the following point over its lines.

   procedure Merge_Into_Next (This : in out Timeline; Point : Knot_Index) is
      Before : constant Knot_Index := This.Prev (Point);
      After  : constant Knot_Index := This.Next (Point);
      Cost   : constant Time := Raw_Cost (This, Point);
   begin
      --  Interpolation inside either old span was within its error of the recorded times, and the new straight line
      --  is within Cost of each old one, as it differs from them by Cost at Point and not at all at either end.
      This.Errors (After) := Time'Max (This.Errors (Point), This.Errors (After)) + Cost;
      if This.Waits (Point) > 0 then
         This.Waits (After) := @ + This.Waits (Point);
         This.Reasons (After) := Merge_Reasons (This.Reasons (After), This.Reasons (Point));
         This.Spread (After) := True;
      end if;
      This.Next (Before) := After;
      This.Prev (After) := Before;
      Heap_Remove (This, Point);
      Free (This, Point);
      Update_Cost (This, Before);
      Update_Cost (This, After);
   end Merge_Into_Next;

   procedure Allocate (This : in out Timeline; Point : out Knot_Index);
   --  Take a free point, merging the cheapest mergeable point first if none is free.

   procedure Allocate (This : in out Timeline; Point : out Knot_Index) is
   begin
      if This.Free_List = No_Knot and then This.Never_Used > This.Capacity then
         --  Each curve has at most a head and a tail that can not be merged, and Capacity is at least eight.
         Merge_Into_Next (This, This.Heap (1));
      end if;

      if This.Free_List /= No_Knot then
         Point := This.Free_List;
         This.Free_List := This.Next (Point);
      else
         Point := This.Never_Used;
         This.Never_Used := @ + 1;
      end if;
      This.Used := @ + 1;
      This.Heap_Positions (Point) := 0;
      This.Prev (Point) := No_Knot;
      This.Next (Point) := No_Knot;
      This.Errors (Point) := 0.0 * s;
      This.Waits (Point) := 0;
      This.Reasons (Point) := No_Reason;
      This.Spread (Point) := False;
   end Allocate;

   procedure Free_Curve (This : in out Timeline; Slot : Curve_Slot);
   --  Release every point of a curve and empty it.

   procedure Free_Curve (This : in out Timeline; Slot : Curve_Slot) is
      Point : Knot_Index := This.Curves (Slot).Head;
      Next  : Knot_Index;
   begin
      while Point /= No_Knot loop
         Next := This.Next (Point);
         if This.Heap_Positions (Point) /= 0 then
            Heap_Remove (This, Point);
         end if;
         Free (This, Point);
         Point := Next;
      end loop;
      This.Curves (Slot) := (others => <>);
   end Free_Curve;

   procedure Trim (This : in out Timeline; Slot : Curve_Slot; Line : File_Line_Count);
   --  Release the points of a curve that only describe lines up to Line, keeping the last point at or before Line as
   --  its head.

   procedure Trim (This : in out Timeline; Slot : Curve_Slot; Line : File_Line_Count) is
      C : Curve renames This.Curves (Slot);
   begin
      while C.Head /= No_Knot and then This.Next (C.Head) /= No_Knot and then This.Lines (This.Next (C.Head)) <= Line
      loop
         declare
            Old_Head : constant Knot_Index := C.Head;
            New_Head : constant Knot_Index := This.Next (Old_Head);
         begin
            if This.Heap_Positions (New_Head) /= 0 then
               Heap_Remove (This, New_Head);
            end if;
            --  Its waits are all at or before Line, so they have happened.
            C.Waits_After_Head := @ - This.Waits (New_Head);
            This.Prev (New_Head) := No_Knot;
            C.Head := New_Head;
            Free (This, Old_Head);
            Update_Cost (This, This.Next (New_Head));
         end;
      end loop;
   end Trim;

   --  Building a pass.

   procedure Create_Head (This : in out Timeline);
   --  Start the curve of the pass being built at Kept_From, with the time of every line before it.

   procedure Create_Head (This : in out Timeline) is
      Point : Knot_Index;
   begin
      Allocate (This, Point);
      This.Lines (Point) := This.Kept_From;
      This.Times (Point) := This.Line_Time;
      This.Owners (Point) := This.Building;
      This.Curves (This.Building).Head := Point;
      This.Curves (This.Building).Tail := Point;
      This.Curves (This.Building).Reference := This.Line_Time;
   end Create_Head;

   procedure Append_Point
     (This : in out Timeline; Line : File_Line_Count; At_Time : Time; Waits : Event_Count; Reason : Reason_Tag);
   --  End the curve of the pass being built with a point at Line.

   procedure Append_Point
     (This : in out Timeline; Line : File_Line_Count; At_Time : Time; Waits : Event_Count; Reason : Reason_Tag)
   is
      Slot  : constant Curve_Slot := This.Building;
      Tail  : constant Knot_Index := This.Curves (Slot).Tail;
      Point : Knot_Index;
   begin
      if Waits > 0
        and then Tail /= This.Curves (Slot).Head
        and then Line = This.Lines (Tail) + 1
        and then This.Times (Tail) = At_Time
        and then This.Times (This.Prev (Tail)) = At_Time
        and then Has_Waits_On_Each_Line (This, Tail, Waits)
      then
         --  Equal counts of waits on consecutive lines, with no time between them or since the start of the tail's
         --  span: spreading the waits evenly over that span extended over this line puts each on its own line, so a
         --  run of them takes one point. Other waits keep a point each until the pool is full, as spreading them would
         --  put some on other lines and change the counts that Remaining gives.
         This.Lines (Tail) := Line;
         This.Waits (Tail) := @ + Waits;
         This.Reasons (Tail) := Merge_Reasons (This.Reasons (Tail), Reason);
         This.Spread (Tail) := True;
         This.Curves (Slot).Waits_After_Head := @ + Waits;
         Update_Cost (This, This.Prev (Tail));
         return;
      end if;

      Allocate (This, Point);
      declare
         Old_Tail : constant Knot_Index := This.Curves (Slot).Tail;
      begin
         This.Lines (Point) := Line;
         This.Times (Point) := At_Time;
         This.Waits (Point) := Waits;
         This.Reasons (Point) := Reason;
         This.Owners (Point) := Slot;
         This.Prev (Point) := Old_Tail;
         This.Next (Old_Tail) := Point;
         This.Curves (Slot).Tail := Point;
         This.Curves (Slot).Waits_After_Head := @ + Waits;
         Update_Cost (This, Old_Tail);
      end;
   end Append_Point;

   procedure Close_Line (This : in out Timeline);
   --  Add a point for the line being added to if it took time or had unknown waits.

   procedure Close_Line (This : in out Timeline) is
   begin
      if This.Line > This.Kept_From and then (This.Line_Has_Time or else This.Line_Waits > 0) then
         if This.Line_Has_Time and then This.Lines (This.Curves (This.Building).Tail) < This.Line - 1 then
            --  The lines since the tail took no time. Without a point at the last of them, this line's time would be
            --  interpolated over them, as if some of it had run before this line started.
            Append_Point
              (This, This.Line - 1, This.Times (This.Curves (This.Building).Tail), Waits => 0, Reason => No_Reason);
         end if;
         Append_Point (This, This.Line, This.Line_Time, This.Line_Waits, This.Line_Reason);
         if This.Published_Exists then
            Trim (This, This.Published, This.Lines (This.Curves (This.Building).Tail));
         end if;
      end if;
      This.Line_Has_Time := False;
      This.Line_Waits := 0;
      This.Line_Reason := No_Reason;
   end Close_Line;

   procedure Advance_To (This : in out Timeline; Line : File_Line_Count);
   --  Make Line the line being added to.

   procedure Advance_To (This : in out Timeline; Line : File_Line_Count) is
   begin
      if Line > This.Line then
         Close_Line (This);
         This.Line := Line;
         if This.Curves (This.Building).Head = No_Knot and then Line > This.Kept_From then
            Create_Head (This);
         end if;
      end if;
   end Advance_To;

   function Intern (This : in out Timeline; Reason : Virtual_String) return Reason_Index;
   --  Return the index of Reason, adding it if it is new.

   function Intern (This : in out Timeline; Reason : Virtual_String) return Reason_Index is
   begin
      for I in 1 .. This.Reasons_Seen loop
         if This.Reason_Texts (I) = Reason then
            return I;
         end if;
      end loop;

      if This.Reasons_Seen < Max_Reasons - 1 then
         This.Reasons_Seen := @ + 1;
         This.Reason_Texts (This.Reasons_Seen) := Reason;
         return This.Reasons_Seen;
      end if;

      This.Reasons_Seen := Max_Reasons;
      This.Reason_Texts (Max_Reasons) := Other_Reasons_Text;
      return Max_Reasons;
   end Intern;

   function Stop_Reason
     (This : in out Timeline; Line : File_Line_Count; Reason : Virtual_String; Unknown_Duration : Boolean)
      return Virtual_String;
   --  Return Reason, or the reason that Add_Stop gives an unexplained stop at Line.

   function Stop_Reason
     (This : in out Timeline; Line : File_Line_Count; Reason : Virtual_String; Unknown_Duration : Boolean)
      return Virtual_String is
   begin
      if not Reason.Is_Empty then
         return Reason;
      elsif not Unknown_Duration then
         return Unexplained_Text;
      end if;

      declare
         Named : constant Virtual_String :=
           "Stop at line " & (+Ada.Strings.Fixed.Trim (Line'Image, Ada.Strings.Both));
      begin
         for I in 1 .. This.Reasons_Seen loop
            if This.Reason_Texts (I) = Named then
               return Named;
            end if;
         end loop;

         if This.Lines_Named < Max_Line_Reasons then
            This.Lines_Named := @ + 1;
            return Named;
         end if;
         return Other_Lines_Text;
      end;
   end Stop_Reason;

   procedure Clear (This : in out Timeline) is
   begin
      This.Heap_Size := 0;
      This.Free_List := No_Knot;
      This.Never_Used := 1;
      This.Used := 0;
      This.Curves := [others => (others => <>)];
      This.Building := 1;
      This.Published := 2;
      This.Building_Active := False;
      This.Published_Exists := False;
      This.Kept_From := 0;
      This.Line := 0;
      This.Line_Time := 0.0 * s;
      This.Line_Has_Time := False;
      This.Line_Waits := 0;
      This.Line_Reason := No_Reason;
      This.Reason_Texts := [others => <>];
      This.Reasons_Seen := 0;
      This.Lines_Named := 0;
   end Clear;

   procedure Start_Pass (This : in out Timeline; Kept_From : File_Line_Count) is
   begin
      This.Curves (This.Building) := (others => <>);
      This.Building_Active := True;
      This.Kept_From := Kept_From;
      This.Line := 0;
      This.Line_Time := 0.0 * s;
      This.Line_Has_Time := False;
      This.Line_Waits := 0;
      This.Line_Reason := No_Reason;
   end Start_Pass;

   procedure Add_Time (This : in out Timeline; Line : File_Line_Count; Amount : Time) is
   begin
      Advance_To (This, Line);
      This.Line_Time := @ + Amount;
      if Amount > 0.0 * s then
         This.Line_Has_Time := True;
      end if;
   end Add_Time;

   procedure Add_Stop
     (This             : in out Timeline;
      Line             : File_Line_Count;
      Reason           : Virtual_String;
      Unknown_Duration : Boolean;
      Known_Duration   : Time)
   is
      Index : Reason_Index;
   begin
      Advance_To (This, Line);
      Index := Intern (This, Stop_Reason (This, Line, Reason, Unknown_Duration));
      declare
         Summary : Stop_Summary renames This.Curves (This.Building).Summaries (Index);
      begin
         Summary.Stops := @ + 1;
         Summary.Known_Time := @ + Known_Duration;
         if Unknown_Duration then
            Summary.Unknown_Stops := @ + 1;
         end if;
      end;
      Add_Time (This, Line, Known_Duration);
      if Unknown_Duration then
         This.Line_Waits := @ + 1;
         This.Line_Reason := Merge_Reasons (This.Line_Reason, Reason_Tag (Index));
      end if;
   end Add_Stop;

   procedure Finish_Pass (This : in out Timeline) is
      Old_Published : constant Curve_Slot := This.Published;
   begin
      Close_Line (This);
      if This.Curves (This.Building).Head = No_Knot then
         Create_Head (This);
      end if;
      if This.Published_Exists then
         Free_Curve (This, Old_Published);
      end if;
      This.Published := This.Building;
      This.Building := Old_Published;
      This.Curves (This.Building) := (others => <>);
      This.Published_Exists := True;
      This.Building_Active := False;
   end Finish_Pass;

   procedure Abandon_Pass (This : in out Timeline) is
   begin
      if This.Building_Active then
         Free_Curve (This, This.Building);
         This.Building_Active := False;
      end if;
   end Abandon_Pass;

   procedure Discard_Before (This : in out Timeline; Completed_Line : File_Line_Count) is
      Cut : File_Line_Count := Completed_Line;
   begin
      if This.Building_Active and then This.Curves (This.Building).Head /= No_Knot then
         Trim (This, This.Building, Completed_Line);
         Cut := File_Line_Count'Max (Cut, This.Lines (This.Curves (This.Building).Tail));
      end if;
      if This.Published_Exists then
         Trim (This, This.Published, Cut);
      end if;
   end Discard_Before;

   function Pass_Active (This : Timeline) return Boolean
   is (This.Building_Active);

   function Has_Published_Pass (This : Timeline) return Boolean
   is (This.Published_Exists);

   function Current_Line (This : Timeline) return File_Line_Count
   is (This.Line);

   function Points_In_Use (This : Timeline) return Knot_Count
   is (This.Used);

   --  Reading.

   type Curve_Value is record
      At_Time     : Time := 0.0 * s;
      Error       : Time := 0.0 * s;
      Waits_After : Event_Count := 0;
   end record;

   function Spread_Waits_After (Waits : Event_Count; Lines_Left, Span_Lines : File_Line_Count) return Event_Count
   is (Event_Count
         (Dimensionless'Ceiling (Dimensionless (Waits) * Dimensionless (Lines_Left) / Dimensionless (Span_Lines))));
   --  The waits of a span of Span_Lines lines that are spread evenly over them and come in the last Lines_Left of
   --  them. The share is taken directly, as one less the share that has run could round up past a whole wait.

   function Value_At (This : Timeline; Slot : Curve_Slot; Line : File_Line_Count) return Curve_Value;
   --  Return the curve's time at the end of Line and the unknown waits after it. Line must not be before the head.

   function Value_At (This : Timeline; Slot : Curve_Slot; Line : File_Line_Count) return Curve_Value is
      C      : Curve renames This.Curves (Slot);
      Point  : Knot_Index := C.Head;
      Before : Event_Count := 0;
      --  Waits of the points after the head up to Point.
      After  : Knot_Index;
   begin
      if Line <= This.Lines (Point) then
         return (At_Time => This.Times (Point), Error => 0.0 * s, Waits_After => C.Waits_After_Head);
      end if;

      loop
         After := This.Next (Point);
         if After = No_Knot then
            return (At_Time => This.Times (Point), Error => 0.0 * s, Waits_After => 0);
         elsif Line < This.Lines (After) then
            declare
               Fraction : constant Dimensionless :=
                 Dimensionless (Line - This.Lines (Point)) / Dimensionless (This.Lines (After) - This.Lines (Point));
            begin
               return
                 (At_Time     => This.Times (Point) + (This.Times (After) - This.Times (Point)) * Fraction,
                  Error       => This.Errors (After),
                  Waits_After =>
                    C.Waits_After_Head
                    - Before
                    - This.Waits (After)
                    + (if This.Spread (After)
                       then
                         Spread_Waits_After
                           (This.Waits (After),
                            Lines_Left => This.Lines (After) - Line,
                            Span_Lines => This.Lines (After) - This.Lines (Point))
                       else This.Waits (After)));
            end;
         end if;

         Before := @ + This.Waits (After);
         Point := After;
         if Line = This.Lines (Point) then
            return (At_Time => This.Times (Point), Error => 0.0 * s, Waits_After => C.Waits_After_Head - Before);
         end if;
      end loop;
   end Value_At;

   function Remaining (This : Timeline; Completed_Line : File_Line_Count) return Remaining_Estimate is
      Building     : Curve renames This.Curves (This.Building);
      Has_Building : constant Boolean := This.Building_Active and then Building.Head /= No_Knot;
      Progress     : constant File_Line_Count := (if Has_Building then This.Lines (Building.Tail) else 0);
      Published    : Curve renames This.Curves (This.Published);
      Result       : Remaining_Estimate;
   begin
      if Has_Building and then Completed_Line < Progress then
         declare
            Value : constant Curve_Value := Value_At (This, This.Building, Completed_Line);
         begin
            Result.Known_Time := This.Times (Building.Tail) - Value.At_Time;
            Result.Error_Bound := Value.Error;
            Result.Unknown_Waits := Value.Waits_After;
            Result.Last_Line := Progress;
         end;

         if This.Published_Exists then
            declare
               Value : constant Curve_Value := Value_At (This, This.Published, Progress);
            begin
               Result.Known_Time := @ + This.Times (Published.Tail) - Value.At_Time;
               Result.Error_Bound := @ + Value.Error;
               Result.Unknown_Waits := @ + Value.Waits_After;
               Result.Complete := True;
               Result.Last_Line := File_Line_Count'Max (Progress, This.Lines (Published.Tail));
            end;
         end if;
      elsif This.Published_Exists then
         declare
            Value : constant Curve_Value := Value_At (This, This.Published, Completed_Line);
         begin
            Result.Known_Time := This.Times (Published.Tail) - Value.At_Time;
            Result.Error_Bound := Value.Error;
            Result.Unknown_Waits := Value.Waits_After;
            Result.Complete := True;
            Result.Last_Line := This.Lines (Published.Tail);
         end;
      else
         Result.Last_Line := Progress;
      end if;

      return Result;
   end Remaining;

   function Total (This : Timeline) return Remaining_Estimate is
      Slot   : constant Curve_Slot := (if This.Published_Exists then This.Published else This.Building);
      C      : Curve renames This.Curves (Slot);
      Result : Remaining_Estimate;
   begin
      if not This.Published_Exists and then not (This.Building_Active and then C.Head /= No_Knot) then
         return Result;
      end if;

      --  Times are cumulative from the start of the file, and Summaries count the stops of every line, including those
      --  before Kept_From and those of released points.
      Result.Known_Time := This.Times (C.Tail);
      for Index in 1 .. This.Reasons_Seen loop
         Result.Unknown_Waits := @ + C.Summaries (Index).Unknown_Stops;
      end loop;
      Result.Complete := This.Published_Exists;
      Result.Last_Line := This.Lines (C.Tail);
      return Result;
   end Total;

   function Error_Ahead (This : Timeline; Completed_Line : File_Line_Count; Window : Time) return Time is
      C       : Curve renames This.Curves (This.Published);
      Point   : Knot_Index;
      After   : Knot_Index;
      Horizon : Time;
      Largest : Time := 0.0 * s;
   begin
      if not This.Published_Exists then
         return Largest;
      end if;

      Horizon := Value_At (This, This.Published, Completed_Line).At_Time + Window;
      Point := C.Head;
      loop
         After := This.Next (Point);
         exit when After = No_Knot or else This.Times (Point) > Horizon;
         if This.Lines (After) > Completed_Line then
            Largest := Time'Max (Largest, This.Errors (After));
         end if;
         Point := After;
      end loop;
      return Largest;
   end Error_Ahead;

   function Reason_Count (This : Timeline) return Reason_Index'Base
   is (This.Reasons_Seen);

   function Reason_Text (This : Timeline; Index : Reason_Index) return Virtual_String
   is (This.Reason_Texts (Index));

   function Summary (This : Timeline; Index : Reason_Index) return Stop_Summary
   is (if This.Published_Exists
       then This.Curves (This.Published).Summaries (Index)
       else This.Curves (This.Building).Summaries (Index));

   procedure Iterate_Unknown_Waits
     (This : Timeline; Completed_Line : File_Line_Count; Process : not null access procedure (Span : Wait_Span))
   is
      procedure Walk (Slot : Curve_Slot; From, Through : File_Line_Count);
      --  Report the waits of a curve on lines after From and up to Through.

      procedure Walk (Slot : Curve_Slot; From, Through : File_Line_Count) is
         Point : Knot_Index := This.Curves (Slot).Head;
         After : Knot_Index;
      begin
         while Point /= No_Knot loop
            After := This.Next (Point);
            exit when After = No_Knot or else This.Lines (Point) >= Through;
            if This.Waits (After) > 0 and then This.Lines (After) > From then
               declare
                  Span  : Wait_Span;
                  First : constant File_Line_Count := This.Lines (Point) + 1;
                  Last  : constant File_Line_Count := File_Line_Count'Min (This.Lines (After), Through);
               begin
                  if This.Spread (After) then
                     Span.First_Line := File_Line_Count'Max (First, From + 1);
                     Span.Last_Line := Last;
                     Span.Waits :=
                       Event_Count
                         (Dimensionless'Ceiling
                            (Dimensionless (This.Waits (After))
                             * Dimensionless (Span.Last_Line - Span.First_Line + 1)
                             / Dimensionless (This.Lines (After) - First + 1)));
                  else
                     Span.First_Line := This.Lines (After);
                     Span.Last_Line := This.Lines (After);
                     Span.Waits := (if This.Lines (After) <= Through then This.Waits (After) else 0);
                  end if;
                  Span.Single_Reason := This.Reasons (After) not in No_Reason | Several_Reasons;
                  if Span.Single_Reason then
                     Span.Reason := Reason_Index (This.Reasons (After));
                  end if;
                  Span.With_Motion := This.Times (After) > This.Times (Point);
                  if Span.Waits > 0 then
                     Process (Span);
                  end if;
               end;
            end if;
            Point := After;
         end loop;
      end Walk;

      Building     : Curve renames This.Curves (This.Building);
      Has_Building : constant Boolean := This.Building_Active and then Building.Head /= No_Knot;
      Progress     : constant File_Line_Count := (if Has_Building then This.Lines (Building.Tail) else Completed_Line);
   begin
      if Has_Building then
         Walk (This.Building, Completed_Line, Progress);
      end if;
      if This.Published_Exists then
         Walk (This.Published, File_Line_Count'Max (Completed_Line, Progress), File_Line_Count'Last);
      end if;
   end Iterate_Unknown_Waits;

   procedure Reset (This : out Countdown) is
   begin
      This := (others => <>);
   end Reset;

   procedure Update
     (This        : in out Countdown;
      Clock       : Time;
      Position    : Planner_Corner_ID;
      At_Position : Time;
      At_Next     : Time;
      Shown       : out Time;
      Revised     : Boolean := False;
      Paused      : Boolean := False)
   is
      Low     : constant Time := Time'Min (At_Next, At_Position);
      High    : constant Time := At_Position;
      Step    : Time;
      Keep    : Dimensionless;
      Target  : Time;
      Counted : Time;
      Moved   : Time;
   begin
      if not This.Started then
         This :=
           (Started     => True,
            Position    => Position,
            Reached_At  => Clock,
            At_Position => At_Position,
            Last_Clock  => Clock,
            Core        => At_Position,
            Offset      => 0.0 * s);
         Shown := At_Position;
         return;
      end if;

      Step := Time'Max (0.0 * s, Clock - This.Last_Clock);
      if Paused then
         --  Rebase the countdown's clock past the pause, so that the time shown stands still and counts down from
         --  there once the machine moves again.
         This.Reached_At := @ + Step;
         Step := 0.0 * s;
      end if;
      --  Keep Easing_Time / (Step + Easing_Time) of what is left to take in, which composes almost like exponential
      --  decay without calling into the math library.
      Keep := Easing_Time / (Step + Easing_Time);
      This.Offset := @ * Keep;

      if Position = This.Position then
         --  Move the countdown with the revision, so that the time shown does not jump, and ease the revision in.
         This.Core := @ + (At_Position - This.At_Position);
         This.Offset := @ - (At_Position - This.At_Position);
      end if;

      if Position = This.Position or else Revised then
         --  At an unchanged position only a revision of the estimate moves the bounds, such as a revised At_Next, and
         --  Revised says that one may have come with a new position. Keep the time shown and ease the change in too.
         Moved := Time'Min (High, Time'Max (Low, This.Core)) - This.Core;
         This.Core := @ + Moved;
         This.Offset := @ - Moved;
      end if;

      if Position /= This.Position then
         This.Position := Position;
         This.Reached_At := Clock;
      end if;
      This.At_Position := At_Position;

      Target := Time'Min (High, Time'Max (Low, At_Position - (Clock - This.Reached_At)));
      Counted := This.Core - Step;
      This.Core := Time'Min (High, Time'Max (Low, Target - (Target - Counted) * Keep));
      This.Last_Clock := Clock;
      Shown := Time'Max (0.0 * s, This.Core + This.Offset);
   end Update;

   function Format_Duration (Value : Time) return Virtual_String;
   --  Format Value as hours, minutes and seconds.

   function Format_Duration (Value : Time) return Virtual_String is
      Seconds : constant Long_Long_Integer :=
        Long_Long_Integer (Dimensionless'Rounding (Time'Max (0.0 * s, Value) / s));

      function Two_Digits (Value : Long_Long_Integer) return String
      is (if Value < 10
          then "0" & Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Both)
          else Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Both));
   begin
      return
        +(Ada.Strings.Fixed.Trim (Long_Long_Integer'Image (Seconds / 3600), Ada.Strings.Both)
          & ":"
          & Two_Digits (Seconds / 60 mod 60)
          & ":"
          & Two_Digits (Seconds mod 60));
   end Format_Duration;

   function Summary (Estimate : Print_Time_Estimate) return Virtual_String is
      function Image (Value : Long_Long_Integer) return Virtual_String
      is (+Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Both));

      Result : Virtual_String;
   begin
      case Estimate.Phase is
         when No_Estimate            =>
            return "No print-time estimate.";

         when Estimate_Cancelled     =>
            return "The print-time estimate of " & Estimate.File_Name & " was cancelled.";

         when Estimating | Estimated =>
            if Estimate.Phase = Estimating then
               Result :=
                 "Estimating "
                 & Estimate.File_Name
                 & ": "
                 & Format_Duration (Estimate.Known_Time)
                 & " so far, "
                 & Image (Long_Long_Integer (Dimensionless'Floor (Estimate.Fraction_Read * 100.0)))
                 & "% of the file accounted for.";
            else
               Result :=
                 "Estimated print time of " & Estimate.File_Name & ": " & Format_Duration (Estimate.Known_Time) & ".";
            end if;

            if not Estimate.Waits.Is_Empty then
               Result := Result & " Plus waits of unknown length: " & Estimate.Waits & ".";
            end if;

            if Estimate.Progress = Running then
               Result :=
                 Result
                 & " Past line "
                 & Image (Long_Long_Integer (Estimate.Executed_Line))
                 & ", "
                 & Format_Duration (Estimate.Remaining_Time)
                 & " left";
               if Estimate.Error_Bound >= 1.0 * s then
                  Result := Result & " (within " & Format_Duration (Estimate.Error_Bound) & ")";
               end if;
               if Estimate.Remaining_Unknown_Waits > 0 then
                  Result := Result & " and " & Image (Estimate.Remaining_Unknown_Waits) & " waits of unknown length";
               end if;
               Result := Result & ".";
            elsif Estimate.Progress = Finished then
               Result := Result & " The file has been sent to the machine.";
            end if;

            if not Estimate.Problem.Is_Empty then
               Result :=
                 Result
                 & " The file would stop at line "
                 & Image (Long_Long_Integer (Estimate.Problem_Line))
                 & ": "
                 & Estimate.Problem;
            end if;
            return Result;
      end case;
   end Summary;

end Prunt.Print_Time_Estimates;
