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

with Prunt.Executed_Position_Rings;

package body Prunt.Executed_Position_Rings_Test is

   pragma Extensions_Allowed (On);

   Stall_Timeout : constant Duration := 10.0;
   --  Far longer than a record that does not wait for a report takes. A record that waits for one that never comes
   --  runs into it.

   function At_X (X : Length) return Position is
   begin
      return [X_Axis => X, others => 0.0 * mm];
   end At_X;

   procedure Test_Block_End_After_Report (T : in out Trendy_Test.Operation'Class) is
      package Ring is new Prunt.Executed_Position_Rings (Capacity => 4);
      Stalled : Boolean := False;
   begin
      T.Register;

      Ring.Reset (At_X (0.0 * mm), Reset_Command_Index => True, Corner => 0);
      Ring.Record_Queued_Position (1, At_X (1.0 * mm), Corner => 1);
      Ring.Report (1);

      --  A position reset at a block end, after the block's last command has been reported.
      Ring.Record_Queued_Position (1, At_X (50.0 * mm), Corner => 2);
      T.Assert (Ring.Is_Idle, "A block end after its last command executed leaves the ring idle");
      T.Assert
        (Ring.Get_Current_Position = At_X (50.0 * mm), "A block end after its last command executed is the position");
      T.Assert (Ring.Get_Current_Corner = 2, "A block end after its last command executed sets the corner");

      --  The block end takes no slot, so the next block can still queue Capacity - 1 unreported commands.
      select
         delay Stall_Timeout;
         Stalled := True;
      then abort
         Ring.Record_Queued_Position (2, At_X (51.0 * mm), Corner => 3);
         Ring.Record_Queued_Position (3, At_X (52.0 * mm), Corner => 3);
         Ring.Record_Queued_Position (4, At_X (53.0 * mm), Corner => 3);
      end select;
      T.Assert (not Stalled, "A reported block end leaves room for Capacity - 1 unreported commands");
      T.Assert (not Ring.Is_Idle, "Unreported commands keep the ring busy");
      T.Assert (Ring.Get_Current_Position = At_X (50.0 * mm), "Unreported commands do not move the position");

      Ring.Report (4);
      T.Assert (Ring.Is_Idle, "Reporting the last command leaves the ring idle");
      T.Assert (Ring.Get_Current_Position = At_X (53.0 * mm), "Reporting the last command applies its position");
   end Test_Block_End_After_Report;

   procedure Test_Block_End_In_Full_Ring (T : in out Trendy_Test.Operation'Class) is
      package Ring is new Prunt.Executed_Position_Rings (Capacity => 4);
      Stalled : Boolean := False;
   begin
      T.Register;

      Ring.Reset (At_X (0.0 * mm), Reset_Command_Index => True, Corner => 0);
      Ring.Record_Queued_Position (1, At_X (1.0 * mm), Corner => 1);
      Ring.Record_Queued_Position (2, At_X (2.0 * mm), Corner => 2);
      Ring.Record_Queued_Position (3, At_X (3.0 * mm), Corner => 3);

      --  The block's last command took the last free slot. An adapter that reports execution only from
      --  Wait_Until_Idle reports nothing until the block end has recorded where the next block starts.
      select
         delay Stall_Timeout;
         Stalled := True;
      then abort
         Ring.Record_Queued_Position (3, At_X (100.0 * mm), Corner => 4);
      end select;
      T.Assert (not Stalled, "A block end in a full ring does not wait for a report");
      T.Assert (not Ring.Is_Idle, "A block end does not report its last command executed");
      T.Assert (Ring.Get_Current_Position = At_X (0.0 * mm), "A block end does not move the executed position");

      Ring.Report (2);
      T.Assert (Ring.Get_Current_Position = At_X (2.0 * mm), "Commands before the block end keep their positions");
      T.Assert (Ring.Get_Current_Corner = 2, "Commands before the block end keep their corners");
      T.Assert (not Ring.Is_Idle, "The block's last command is still unreported");

      Ring.Report (3);
      T.Assert (Ring.Is_Idle, "Reporting the block's last command leaves the ring idle");
      T.Assert
        (Ring.Get_Current_Position = At_X (100.0 * mm), "Reporting the block's last command applies the block end");
      T.Assert (Ring.Get_Current_Corner = 4, "Reporting the block's last command applies the block end's corner");
   end Test_Block_End_In_Full_Ring;

   procedure Test_Block_Ends_Without_Moves (T : in out Trendy_Test.Operation'Class) is
      package Ring is new Prunt.Executed_Position_Rings (Capacity => 4);
      Stalled : Boolean := False;
   begin
      T.Register;

      Ring.Reset (At_X (0.0 * mm), Reset_Command_Index => True, Corner => 0);
      Ring.Record_Queued_Position (1, At_X (1.0 * mm), Corner => 1);
      Ring.Record_Queued_Position (2, At_X (2.0 * mm), Corner => 2);
      Ring.Record_Queued_Position (3, At_X (3.0 * mm), Corner => 3);

      --  Several position resets in a row, each ending a block with no commands of its own.
      select
         delay Stall_Timeout;
         Stalled := True;
      then abort
         Ring.Record_Queued_Position (3, At_X (10.0 * mm), Corner => 3);
         Ring.Record_Queued_Position (3, At_X (20.0 * mm), Corner => 3);
         Ring.Record_Queued_Position (3, At_X (30.0 * mm), Corner => 3);
      end select;
      T.Assert (not Stalled, "Block ends without commands do not wait for a report");

      Ring.Report (3);
      T.Assert (Ring.Get_Current_Position = At_X (30.0 * mm), "The last block end wins");

      Ring.Record_Queued_Position (3, At_X (40.0 * mm), Corner => 3);
      T.Assert (Ring.Is_Idle, "A block end after its last command executed leaves the ring idle");
      T.Assert
        (Ring.Get_Current_Position = At_X (40.0 * mm), "A block end after its last command executed is the position");
   end Test_Block_Ends_Without_Moves;

   procedure Test_Command_Waits_In_Full_Ring (T : in out Trendy_Test.Operation'Class) is
      package Ring is new Prunt.Executed_Position_Rings (Capacity => 4);
      Waited  : Boolean := False;
      Stalled : Boolean := False;
   begin
      T.Register;

      Ring.Reset (At_X (0.0 * mm), Reset_Command_Index => True, Corner => 0);
      Ring.Record_Queued_Position (1, At_X (1.0 * mm), Corner => 1);
      Ring.Record_Queued_Position (2, At_X (2.0 * mm), Corner => 2);
      Ring.Record_Queued_Position (3, At_X (3.0 * mm), Corner => 3);

      --  Nothing reports, so a command past Capacity - 1 unreported ones can only return by not waiting.
      select
         delay 0.2;
         Waited := True;
      then abort
         Ring.Record_Queued_Position (4, At_X (4.0 * mm), Corner => 4);
      end select;
      T.Assert (Waited, "A command waits while Capacity - 1 commands are unreported");

      Ring.Report (1);
      select
         delay Stall_Timeout;
         Stalled := True;
      then abort
         Ring.Record_Queued_Position (4, At_X (4.0 * mm), Corner => 4);
      end select;
      T.Assert (not Stalled, "A report makes room for the next command");

      Ring.Report (4);
      T.Assert (Ring.Is_Idle, "Reporting the last command leaves the ring idle");
      T.Assert (Ring.Get_Current_Position = At_X (4.0 * mm), "Reporting the last command applies its position");
   end Test_Command_Waits_In_Full_Ring;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Block_End_After_Report'Access,
        Test_Block_End_In_Full_Ring'Access,
        Test_Block_Ends_Without_Moves'Access,
        Test_Command_Waits_In_Full_Ring'Access]);

end Prunt.Executed_Position_Rings_Test;
