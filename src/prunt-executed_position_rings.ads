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

generic
   Capacity : Positive;
   --  Number of ring slots. One slot is always left empty, so at most Capacity - 1 queued commands wait to be
   --  reported executed before Record_Queued_Position waits for a report.
package Prunt.Executed_Position_Rings is
   --  Carries the positions of queued commands from the step generator to the hardware's execution reports, so that
   --  Prunt knows where the machine is once a command has executed. One task records positions and one task reports
   --  execution at a time. Any task may call the functions.
   --
   --  We use a package here rather than a protected object as this needs to be lock free to be used in the realtime
   --  path. In practice, a lock here would probably be fine, but it is still better to avoid it if we can.

   procedure Reset (Pos : Position; Reset_Command_Index : Boolean; Corner : Planner_Corner_ID);
   --  Start again from Pos with nothing queued. Set Reset_Command_Index when the hardware's command indices start
   --  over. Leave it False when cancelling queued work, so that a position recorded against the last queued command
   --  still counts as executed. Corner is the last primary planner corner sent to the hardware. Call this only while
   --  neither of the other procedures runs.

   procedure Record_Queued_Position (Index : Command_Index; Pos : Position; Corner : Planner_Corner_ID);
   --  Record that the machine is at Pos once command Index has executed, and that the primary planner's corners up
   --  to Corner were sent to the hardware before it. Call this before queuing command Index. Indices and corners must
   --  not decrease.
   --
   --  Several positions may share an index and the last one wins, so a block end can record where the next block
   --  starts, which differs from its last command's position after a position reset or a homing move. Such a position
   --  replaces the one recorded for the same index rather than taking another slot, so it does not wait for a report
   --  even when the ring is full. A position for a later index waits while Capacity - 1 queued commands are
   --  unreported.

   procedure Report (Index : Command_Index);
   --  Report that every command up to Index has executed. Index must not decrease.

   function Get return Command_Index;
   --  Return the last command reported executed.

   function Is_Idle return Boolean;
   --  Return True when execution has caught up to every queued command.

   function Get_Current_Corner return Planner_Corner_ID;
   --  Return the last primary planner corner whose motion the hardware has reported executed. Unlike the step
   --  generator's corner, which counts a corner once it has been sent, this trails the motion by at most a command.

   function Get_Current_Position return Position;
   --  Return the position recorded for the last executed command. Note that this function may return parts from
   --  different position reports while commands are executing. This is really only intended for retrieval of a
   --  value for status reporting purposes, and for cancellation once execution has stopped.

private

   type Atomic_Command_Index is new Command_Index with Atomic, Volatile;
   type Atomic_Corner_ID is new Planner_Corner_ID with Atomic, Volatile;
   type Atomic_Length is new Length with Atomic, Volatile;

   type Pending_Position_Ring_Index is new Positive range 1 .. Capacity with Atomic, Volatile;

   type Atomic_Position_Array is array (Axis_Name) of Atomic_Length;

   type Slot_Claim is (Open, Amending, Sealed) with Atomic, Size => 32;
   --  Who may touch a published entry's position. Record_Queued_Position moves the last entry from Open to Amending
   --  while it replaces the position, and back. Report moves the last entry it takes from Open to Sealed before it
   --  reads the position, so that neither reads a position the other is writing, and a position replaced after Report
   --  has read it is recorded again rather than lost.

   type Pending_Position_Slot is record
      Index : Atomic_Command_Index := 0;
      --  Command index associated with this queued position.

      Pos : Atomic_Position_Array := [others => Atomic_Length (0.0 * mm)];
      --  Queued cartesian position for this command.

      Corner : Atomic_Corner_ID := 0;
      --  Last primary planner corner sent before this command.

      Claim : aliased Slot_Claim := Open;
      --  Whether Pos and Corner may change. See Slot_Claim.
   end record;

   type Pending_Position_Slots is array (Pending_Position_Ring_Index) of Pending_Position_Slot;

   function Next_Slot (Slot : Pending_Position_Ring_Index) return Pending_Position_Ring_Index;

   function Previous_Slot (Slot : Pending_Position_Ring_Index) return Pending_Position_Ring_Index;

   function Advance_Slot (Slot : Pending_Position_Ring_Index; Count : Natural) return Pending_Position_Ring_Index;

   function Slot_Distance (From_Slot, To_Slot : Pending_Position_Ring_Index) return Natural;

   procedure Write_Position (Target : out Atomic_Position_Array; Pos : Position);

   function Read_Position (Source : Atomic_Position_Array) return Position;

   Pending_Position_Write_Slot : Pending_Position_Ring_Index := Pending_Position_Ring_Index'First;
   --  Next ring slot the producer will try to publish into. One slot is always left empty, so the ring is full when
   --  advancing this slot would collide with Pending_Position_Read_Slot.

   Pending_Position_Read_Slot : Pending_Position_Ring_Index := Pending_Position_Ring_Index'First;
   --  Next ring slot the consumer will examine when advancing executed position state. The ring is empty when this
   --  matches Pending_Position_Write_Slot.

   type Read_Slot_Move_Count is mod 2**32 with Atomic, Volatile;

   Read_Slot_Moves : Read_Slot_Move_Count := 0;
   --  Counts the moves of Pending_Position_Read_Slot, each counted after any committed state it carries is written
   --  and before the move. A reader that finds the same count before and after reading the ring has read no entry
   --  that was overwritten meanwhile, which comparing the slot itself does not show once it has gone all the way
   --  round the ring.

   Pending_Positions : Pending_Position_Slots := [others => <>];
   --  Fixed-capacity SPSC ring carrying queued positions from step generation to execution reporting.

   Last_Command_Executed_Index : Atomic_Command_Index := 0;
   --  Highest command index reported as fully executed.

   Current_Position_Data : Atomic_Position_Array := [others => Atomic_Length (0.0 * mm)];
   --  Last committed executed cartesian position.

   Current_Corner_Data : Atomic_Corner_ID := 0;
   --  Last committed executed primary planner corner.

end Prunt.Executed_Position_Rings;
