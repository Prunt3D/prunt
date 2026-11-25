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

with Ada.Containers.Indefinite_Holders;
with Prunt.Module_Types; use Prunt.Module_Types;
with Prunt.Motion_Planner;

package Prunt.Worker_Release_Test_Support is
   --  Helpers for tests that release a module after its background worker has failed or stalled.

   type Read_Mode is (Succeed, Fail, Stall);
   --  Fail raises Hardware_Communication_Error as a hardware callback does after a communications failure. Stall
   --  blocks the read until the next Reset, then continues as the new mode says.

   type Read_Count_Array is array (Read_Mode) of Natural;

   protected type Read_Fault is
      procedure Reset (Mode : Read_Mode);
      --  Clear the read count and set how reads behave, including reads that are stalled now.

      procedure Record_Read (Mode : out Read_Mode);
      --  Count a read and return how it has to behave.

      entry Wait_Until_Not_Stalled (Mode : out Read_Mode);
      --  Wait until a read that Record_Read counted as stalled has been released, and return the mode of the Reset
      --  that released it, which is the first Reset to a mode other than Stall after the read was counted.

      entry Wait_For_Read;
      --  Wait until a read has been counted since the last Reset.
   private
      Current_Mode   : Read_Mode := Succeed;
      Read_Count     : Natural := 0;
      Pending_Stalls : Natural := 0;
      --  Reads counted as stalled that no Reset has released yet.
      Released       : Read_Count_Array := [others => 0];
      --  Released stalled reads, by the mode that released them, that have not left Wait_Until_Not_Stalled yet. A
      --  read can be counted before it waits, so the mode that released it must outlast later Resets.
   end Read_Fault;

   procedure Read (Fault : in out Read_Fault);
   --  Count a hardware read made by a test hardware callback and behave as Fault's mode says.

   function Read_Seen (Fault : in out Read_Fault; Timeout : Duration) return Boolean;
   --  Return whether a read was counted within Timeout. A worker whose counted read failed can never accept Stop
   --  again, and one whose counted read stalled cannot accept it until the read is released, by the first Reset to a
   --  mode other than Stall even if the worker has not started waiting yet.

   type Unused_Planner is new Planner_Interface with null record;
   --  A planner for module tests whose Start ignores it. Its functions raise Program_Error and its procedures do
   --  nothing.

   overriding
   function Get_Last_Position (This : Unused_Planner) return Position
   is (raise Program_Error);
   overriding
   function Next_Move_Starts_From_Stop (This : Unused_Planner) return Boolean
   is (raise Program_Error);
   overriding
   function Get_Last_Kinematic_Parameters (This : Unused_Planner) return Motion_Planner.Kinematic_Parameters
   is (raise Program_Error);
   overriding
   function Get_State_Anchor_Corner_ID (This : Unused_Planner) return Planner_Corner_ID
   is (raise Program_Error);
   overriding
   function Get_Last_Executed_Corner_ID (This : Unused_Planner) return Planner_Corner_ID
   is (raise Program_Error);
   overriding
   procedure Mark_Axis_Homed (This : Unused_Planner; Axis : Axis_Name) is null;
   overriding
   procedure Mark_Axis_Unhomed (This : Unused_Planner; Axis : Axis_Name) is null;
   overriding
   function Axis_Is_Homed (This : Unused_Planner; Axis : Axis_Name) return Boolean
   is (raise Program_Error);
   overriding
   function Cancellation_Is_Active (This : Unused_Planner) return Boolean
   is (raise Program_Error);
   overriding
   function Is_Estimate (This : Unused_Planner) return Boolean
   is (raise Program_Error);
   overriding
   procedure Add_Corner
     (This          : Unused_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is null;
   overriding
   procedure Add_Helix
     (This          : Unused_Planner;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True)
   is null;
   overriding
   procedure Add_Corner_Data (This : Unused_Planner; Corner_Data : Extra_Corner_Data'Class) is null;
   overriding
   procedure Flush
     (This        : Unused_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is null;
   overriding
   procedure Resolve_Homing_Move (This : Unused_Planner; Stopped_Position : Position) is null;
   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Unused_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
   is null;
   overriding
   procedure Change_Move_Limits (This : Unused_Planner; Limits : Motion_Planner.Motion_Limits) is null;
   overriding
   function Get_Move_Limits (This : Unused_Planner) return Motion_Planner.Motion_Limits
   is (raise Program_Error);
   overriding
   procedure Flush_And_Reset_Position
     (This          : Unused_Planner;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False)
   is null;

   generic
   package Flush_Recording is
      --  Instantiate this where the module under test is instantiated. A holder declared any shallower fails the
      --  accessibility check when it stores that module's events.

      package Flushed_Events is new Ada.Containers.Indefinite_Holders (Extra_Block_Resetting_Data'Class);

      type Recording_Planner is new Unused_Planner with record
         Flushed : not null access Flushed_Events.Holder;
      end record;
      --  A planner that keeps the block-end event of the last flush.

      overriding
      procedure Flush
        (This        : Recording_Planner;
         Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
         Live_Scales : Boolean := True);
   end Flush_Recording;

   type Idle_Block_End is new Block_End_Context with null record;
   --  The end of a block on a machine that is already idle. Log messages are dropped.

   overriding
   function Get_Last_Command_Index (This : Idle_Block_End) return Command_Index
   is (0);
   overriding
   procedure Wait_For_Idle (This : Idle_Block_End) is null;
   overriding
   procedure Catch_Up_Planner_State (This : Idle_Block_End) is null;
   overriding
   procedure Prepare_Config_For_Save (This : Idle_Block_End) is null;
   overriding
   procedure Log (This : Idle_Block_End; Message : Virtual_String) is null;
   overriding
   procedure Log_If_Interactive (This : Idle_Block_End; Message : Virtual_String) is null;
   overriding
   function Cancellation_Is_Active (This : Idle_Block_End) return Boolean
   is (False);
   overriding
   function Extrusion_Is_Allowed (This : Idle_Block_End) return Boolean
   is (True);

end Prunt.Worker_Release_Test_Support;
