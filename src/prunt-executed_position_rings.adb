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

with System.Atomic_Operations.Exchange;

package body Prunt.Executed_Position_Rings is

   package Claim_Atomics is new System.Atomic_Operations.Exchange (Slot_Claim);

   function Next_Slot (Slot : Pending_Position_Ring_Index) return Pending_Position_Ring_Index is
   begin
      if Slot = Pending_Position_Ring_Index'Last then
         return Pending_Position_Ring_Index'First;
      else
         return Slot + 1;
      end if;
   end Next_Slot;

   function Previous_Slot (Slot : Pending_Position_Ring_Index) return Pending_Position_Ring_Index is
   begin
      if Slot = Pending_Position_Ring_Index'First then
         return Pending_Position_Ring_Index'Last;
      else
         return Slot - 1;
      end if;
   end Previous_Slot;

   function Advance_Slot (Slot : Pending_Position_Ring_Index; Count : Natural) return Pending_Position_Ring_Index is
      First_Pos : constant Natural := Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'First);
      Span      : constant Natural :=
        Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'Last) - First_Pos + 1;
   begin
      return
        Pending_Position_Ring_Index'Val
          (First_Pos + (Pending_Position_Ring_Index'Pos (Slot) - First_Pos + Count) mod Span);
   end Advance_Slot;

   function Slot_Distance (From_Slot, To_Slot : Pending_Position_Ring_Index) return Natural is
      First_Pos : constant Natural := Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'First);
      Span      : constant Natural :=
        Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'Last) - First_Pos + 1;
      From_Pos  : constant Natural := Pending_Position_Ring_Index'Pos (From_Slot) - First_Pos;
      To_Pos    : constant Natural := Pending_Position_Ring_Index'Pos (To_Slot) - First_Pos;
   begin
      if To_Pos >= From_Pos then
         return To_Pos - From_Pos;
      else
         return Span - (From_Pos - To_Pos);
      end if;
   end Slot_Distance;

   procedure Write_Position (Target : out Atomic_Position_Array; Pos : Position) is
   begin
      for A in Axis_Name loop
         Target (A) := Atomic_Length (Pos (A));
      end loop;
   end Write_Position;

   function Read_Position (Source : Atomic_Position_Array) return Position is
   begin
      return Pos : Position do
         for A in Axis_Name loop
            Pos (A) := Length (Source (A));
         end loop;
      end return;
   end Read_Position;

   procedure Reset (Pos : Position; Reset_Command_Index : Boolean; Corner : Planner_Corner_ID) is
   begin
      if Capacity < 2 then
         raise Constraint_Error with "An executed position ring needs a capacity of at least 2.";
      end if;

      Read_Slot_Moves := @ + 1;
      Pending_Position_Write_Slot := Pending_Position_Ring_Index'First;
      Pending_Position_Read_Slot := Pending_Position_Ring_Index'First;

      if Reset_Command_Index then
         Last_Command_Executed_Index := 0;
      end if;
      Write_Position (Current_Position_Data, Pos);
      Current_Corner_Data := Atomic_Corner_ID (Corner);
   end Reset;

   procedure Record_Queued_Position (Index : Command_Index; Pos : Position; Corner : Planner_Corner_ID) is
      Write_Slot      : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
      Last_Slot       : constant Pending_Position_Ring_Index := Previous_Slot (Write_Slot);
      Next_Write_Slot : constant Pending_Position_Ring_Index := Next_Slot (Write_Slot);
      Slot            : Pending_Position_Slot renames Pending_Positions (Write_Slot);
   begin
      loop
         declare
            Executed : constant Command_Index := Command_Index (Last_Command_Executed_Index);
            Empty    : constant Boolean := Pending_Position_Read_Slot = Write_Slot;
         begin
            if Empty or else Command_Index (Pending_Positions (Last_Slot).Index) <= Executed then
               --  Every queued command has been reported executed, so the entries left, if any, were recorded after
               --  Report last looked. Report changes nothing until a later command executes, which cannot happen
               --  before this one is queued, so apply them here, and Pos too if its command has executed. Left in the
               --  ring, they would take slots that no report frees.
               if Index <= Executed then
                  Write_Position (Current_Position_Data, Pos);
                  Current_Corner_Data := Atomic_Corner_ID (Corner);
                  if not Empty then
                     Read_Slot_Moves := @ + 1;
                     Pending_Position_Read_Slot := Write_Slot;
                  end if;
                  return;
               elsif not Empty then
                  Current_Position_Data := Pending_Positions (Last_Slot).Pos;
                  Current_Corner_Data := Pending_Positions (Last_Slot).Corner;
                  Read_Slot_Moves := @ + 1;
                  Pending_Position_Read_Slot := Write_Slot;
               end if;
               exit;
            elsif Command_Index (Pending_Positions (Last_Slot).Index) = Index then
               --  A block end records where the next block starts against its last command, which has not been
               --  reported yet. Replace that command's position rather than take another slot: the ring may be full,
               --  and an adapter may only report execution from Wait_Until_Idle, which the block end has yet to call.
               declare
                  Expected : aliased Slot_Claim := Open;
               begin
                  if Claim_Atomics.Atomic_Compare_And_Exchange
                       (Pending_Positions (Last_Slot).Claim, Expected, Desired => Amending)
                  then
                     Write_Position (Pending_Positions (Last_Slot).Pos, Pos);
                     Pending_Positions (Last_Slot).Corner := Atomic_Corner_ID (Corner);
                     Pending_Positions (Last_Slot).Claim := Open;
                     return;
                  end if;
               end;
               --  Report has sealed the entry and may have read the old position, so record Pos after it. Report is
               --  running now, so if the ring is full it soon frees it.
            end if;
         end;

         exit when Next_Write_Slot /= Pending_Position_Read_Slot;

         --  We can delay here since the implementation should have a very full queue at this point.
         delay 0.01;
      end loop;

      Slot.Index := Atomic_Command_Index (Index);
      Write_Position (Slot.Pos, Pos);
      Slot.Corner := Atomic_Corner_ID (Corner);
      Slot.Claim := Open;
      Pending_Position_Write_Slot := Next_Write_Slot;
   end Record_Queued_Position;

   procedure Report (Index : Command_Index) is
      Current_Report_Index : constant Command_Index := Command_Index (Last_Command_Executed_Index);
      Write_Slot_Snapshot  : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
   begin
      if Index < Current_Report_Index then
         raise Constraint_Error with "Executed command index moved backwards.";
      end if;

      if Index = Current_Report_Index then
         return;
      end if;

      if Pending_Position_Read_Slot /= Write_Slot_Snapshot then
         --  Perform an optimistic jump to the expected position of the target indext and then move backwards or
         --  forwards for there as required.
         declare
            Initial_Read_Slot       : constant Pending_Position_Ring_Index := Pending_Position_Read_Slot;
            Pending_Count           : constant Natural := Slot_Distance (Initial_Read_Slot, Write_Slot_Snapshot);
            Expected_Consumed_Count : constant Natural :=
              (if Index - Current_Report_Index >= Command_Index (Pending_Count)
               then Pending_Count
               else Natural (Index - Current_Report_Index));
            Search_Read_Slot        : Pending_Position_Ring_Index :=
              Advance_Slot (Initial_Read_Slot, Expected_Consumed_Count);
         begin
            while Search_Read_Slot /= Initial_Read_Slot
              and then Command_Index (Pending_Positions (Previous_Slot (Search_Read_Slot)).Index) > Index
            loop
               Search_Read_Slot := Previous_Slot (Search_Read_Slot);
            end loop;

            while Search_Read_Slot /= Write_Slot_Snapshot
              and then Command_Index (Pending_Positions (Search_Read_Slot).Index) <= Index
            loop
               Search_Read_Slot := Next_Slot (Search_Read_Slot);
            end loop;

            if Search_Read_Slot /= Initial_Read_Slot then
               declare
                  Last_Slot : constant Pending_Position_Ring_Index := Previous_Slot (Search_Read_Slot);
                  Expected  : aliased Slot_Claim := Open;
               begin
                  if not Claim_Atomics.Atomic_Compare_And_Exchange
                           (Pending_Positions (Last_Slot).Claim, Expected, Desired => Sealed)
                    and then Expected = Amending
                  then
                     --  Record_Queued_Position is replacing this entry's position. Leave the entry in the ring, as one
                     --  recorded after its command was reported, and take only the entries before it. Only the last
                     --  entry changes, so those are complete.
                     Search_Read_Slot := Last_Slot;
                  end if;
               end;
            end if;

            if Search_Read_Slot /= Initial_Read_Slot then
               Current_Position_Data := Pending_Positions (Previous_Slot (Search_Read_Slot)).Pos;
               Current_Corner_Data := Pending_Positions (Previous_Slot (Search_Read_Slot)).Corner;
               Read_Slot_Moves := @ + 1;
            end if;

            Pending_Position_Read_Slot := Search_Read_Slot;
         end;
      end if;

      Last_Command_Executed_Index := Atomic_Command_Index (Index);
   end Report;

   function Get return Command_Index is
   begin
      return Command_Index (Last_Command_Executed_Index);
   end Get;

   function Is_Idle return Boolean is
      Write_Slot : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
   begin
      --  Entries recorded after their index was reported stay in the ring until a later command executes.
      return
        Pending_Position_Read_Slot = Write_Slot
        or else
          Command_Index (Pending_Positions (Previous_Slot (Write_Slot)).Index)
          <= Command_Index (Last_Command_Executed_Index);
   end Is_Idle;

   function Get_Current_Corner return Planner_Corner_ID is
      Moves      : constant Read_Slot_Move_Count := Read_Slot_Moves;
      Read_Slot  : constant Pending_Position_Ring_Index := Pending_Position_Read_Slot;
      Executed   : constant Command_Index := Command_Index (Last_Command_Executed_Index);
      Write_Slot : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
      Slot       : Pending_Position_Ring_Index := Read_Slot;
      Result     : Planner_Corner_ID := Planner_Corner_ID (Current_Corner_Data);
   begin
      --  As in Get_Current_Position, entries recorded after Report last looked may already have executed.
      while Slot /= Write_Slot and then Command_Index (Pending_Positions (Slot).Index) <= Executed loop
         Result := Planner_Corner_ID (Pending_Positions (Slot).Corner);
         Slot := Next_Slot (Slot);
      end loop;

      if Read_Slot_Moves /= Moves then
         return Planner_Corner_ID (Current_Corner_Data);
      end if;

      return Result;
   end Get_Current_Corner;

   function Get_Current_Position return Position is
      Moves      : constant Read_Slot_Move_Count := Read_Slot_Moves;
      Read_Slot  : constant Pending_Position_Ring_Index := Pending_Position_Read_Slot;
      Executed   : constant Command_Index := Command_Index (Last_Command_Executed_Index);
      Write_Slot : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
      Slot       : Pending_Position_Ring_Index := Read_Slot;
      Result     : Position := Read_Position (Current_Position_Data);
   begin
      --  Report ignores an index it has already reported, and leaves an entry that Record_Queued_Position is
      --  replacing, so entries whose commands have executed can stay in the ring: one recorded while Report was
      --  finishing, or a block end's position recorded while Report read its last command's. Apply such entries here.
      --  An entry can only be overwritten after Read_Slot has moved past it, so the entries read here are intact if
      --  Read_Slot has not moved, as Read_Slot_Moves tells.
      while Slot /= Write_Slot and then Command_Index (Pending_Positions (Slot).Index) <= Executed loop
         Result := Read_Position (Pending_Positions (Slot).Pos);
         Slot := Next_Slot (Slot);
      end loop;

      if Read_Slot_Moves /= Moves then
         --  Report has applied entries since this started, so the committed position is the latest.
         return Read_Position (Current_Position_Data);
      end if;

      return Result;
   end Get_Current_Position;

end Prunt.Executed_Position_Rings;
