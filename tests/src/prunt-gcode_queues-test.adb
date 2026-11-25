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

with Ada.Exceptions;
with Prunt.Mockable.Directories;
with Prunt.Mockable.Text_IO;

package body Prunt.Gcode_Queues.Test is

   pragma Extensions_Allowed (On);

   function Not_Running return Boolean
   is (False);
   --  For Try_Set_File, Try_Set_Estimate, Try_Set_Control and Try_Claim: no G-code that the queue no longer knows
   --  about is still running.

   function Still_Running return Boolean
   is (True);
   --  For Try_Set_File, Try_Set_Estimate, Try_Set_Control and Try_Claim: G-code that the queue has handed out, such as
   --  a file whose lines have all been read or a dispatched command, is still running.

   procedure Test_Barrier_False (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q           : Queue;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;

      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("Barrier should be closed");
      else
         null;
      end select;
   end Test_Barrier_False;

   procedure Test_Cancel_All (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Succeeded  : Boolean;
      Submission : File_Submission_Result;
      Filename   : constant String := Prunt.Next_Test_Filename;
      File       : Mockable.Text_IO.File_Type;
      Q          : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X1");
      File.Close;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");

      Q.Cancel_All;
      T.Assert (Q.Get_Current_File = "", "File not cancelled");
      T.Assert (Q.Get_Current_Line_Number = 0, "Line number not reset");

      Q.Try_Set_Command ("M112", 1, Succeeded);
      T.Assert (Succeeded, "Failed to queue command after cancelling file");
      Q.Cancel_All;
      T.Assert (Q.Get_Current_Command = "", "Command not cancelled");
   end Test_Cancel_All;

   procedure Test_Cancel_All_Makes_Dequeued_Lines_Stale (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Succeeded      : Boolean;
      Submission     : File_Submission_Result;
      Filename       : constant String := Prunt.Next_Test_Filename;
      File           : Mockable.Text_IO.File_Type;
      Line           : Virtual_String;
      Command_Source : Queue_Item_Source;
      File_Source    : Queue_Item_Source;
      Next_Source    : Queue_Item_Source;
      End_Of_Item    : Boolean;
      Stopped        : Boolean;
      Q              : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X1");
      File.Put_Line ("G1 X2");
      File.Close;

      Q.Try_Set_Command ("G28", 1, Succeeded);
      T.Assert (Succeeded, "Failed to queue command");
      Q.Get_Next_Line (Line, Command_Source, End_Of_Item, Stopped);
      T.Assert (Line = "G28", "Wrong command line");
      T.Assert (not Q.Line_Is_Stale (Command_Source), "Command should be current until Cancel_All");

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");
      Q.Get_Next_Line (Line, File_Source, End_Of_Item, Stopped);
      T.Assert (Line = "G1 X1", "Wrong file line");
      T.Assert (not Q.Line_Is_Stale (File_Source), "File line should be current until Cancel_All");

      --  A cancellation that completes after a line is dequeued, but before its consumer can hold cancellation off,
      --  must leave that line recognisably stale even once new work is queued.
      Q.Cancel_All;
      T.Assert (Q.Line_Is_Stale (Command_Source), "Command dequeued before Cancel_All should be stale");
      T.Assert (Q.Line_Is_Stale (File_Source), "File line dequeued before Cancel_All should be stale");

      Q.Try_Set_Command ("G28", 2, Succeeded);
      T.Assert (Succeeded, "Failed to queue command after Cancel_All");
      Q.Get_Next_Line (Line, Next_Source, End_Of_Item, Stopped);
      T.Assert (Next_Source.Command_ID = 2, "Wrong command after Cancel_All");
      T.Assert (not Q.Line_Is_Stale (Next_Source), "Command dequeued after Cancel_All should be current");
      T.Assert (Q.Line_Is_Stale (Command_Source), "Earlier command should stay stale");

      --  Only Cancel_All starts a new generation, so a file cancelled by its own consumer does not drop other lines.
      Q.Cancel_File;
      Q.Cancel_Command;
      T.Assert (not Q.Line_Is_Stale (Next_Source), "Cancel_File and Cancel_Command should not make lines stale");
   end Test_Cancel_All_Makes_Dequeued_Lines_Stale;

   procedure Test_Cancel_Command (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Succeeded : Boolean;
      Q         : Queue;

      Q.Try_Set_Command ("M112", 1, Succeeded);
      T.Assert (Succeeded, "Failed to queue command");

      Q.Cancel_Command;
      T.Assert (Q.Get_Current_Command = "", "Command not cancelled");
   end Test_Cancel_Command;

   procedure Test_Cancel_File (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Submission : File_Submission_Result;
      Filename   : constant String := Prunt.Next_Test_Filename;
      File       : Mockable.Text_IO.File_Type;
      Q          : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("M112");
      File.Close;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");

      Q.Cancel_File;
      T.Assert (Q.Get_Current_File = "", "File not cancelled");
   end Test_Cancel_File;

   procedure Test_Cancel_File_No_File (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q : Queue;

      Q.Cancel_File;
   end Test_Cancel_File_No_File;

   procedure Test_Command_Queue_Success (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Succeeded   : Boolean;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Cmd         : constant Virtual_String := "G28";
      Q           : Queue;

      Q.Try_Set_Command (Cmd, 42, Succeeded);
      T.Assert (Succeeded, "Failed to queue command");
      T.Assert (Q.Get_Current_Command = Cmd, "Current command not set");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = Cmd, "Wrong command line");
      T.Assert (Source.Kind = Command_Item, "Wrong item kind");
      T.Assert (Source.Command_ID = 42, "Wrong command ID");
      T.Assert (End_Of_Item, "Command should end the item");
      T.Assert (not Stopped, "Command should not stop the queue");
      T.Assert (Q.Get_Current_Command = "", "Current command should be cleared");
   end Test_Command_Queue_Success;

   procedure Test_Empty_Command (T : in out Trendy_Test.Operation'Class) is
      use type Machine_Control.Submission_Result;
   begin
      T.Register;

      Succeeded   : Boolean;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Filename    : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Feedrate    : constant Machine_Control.Request := (Kind => Machine_Control.Feedrate_Scale_Request, Scale => 1.5);
      Result      : Machine_Control.Submission_Result;
      Q           : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1");
      File.Close;

      Q.Try_Set_Command ("", 5, Succeeded);
      T.Assert (Succeeded, "Failed to queue an empty command");

      --  The empty command occupies the queue as any other command does.
      Q.Try_Set_Command ("G28", 6, Succeeded);
      T.Assert (not Succeeded, "A queued empty command should block another command");
      Q.Try_Set_Control (Feedrate, 7, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Control_Busy, "A queued empty command should block control requests");
      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "A queued empty command should block estimates");
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded, "A queue with an empty command waiting cannot be claimed");

      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      else
         T.Fail ("A queued empty command should open the barrier");
      end select;
      T.Assert (Line = "", "An empty command should be returned as an empty line");
      T.Assert (Source.Kind = Command_Item, "Wrong item kind");
      T.Assert (Source.Command_ID = 5, "Wrong command ID");
      T.Assert (End_Of_Item, "Command should end the item");
      T.Assert (not Stopped, "Command should not stop the queue");

      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("A dequeued empty command should not be returned again");
      else
         null;
      end select;

      Q.Try_Set_Command ("G28", 8, Succeeded);
      T.Assert (Succeeded, "A dequeued empty command should not block the next command");
      Q.Cancel_Command;

      Q.Try_Set_Command ("", 9, Succeeded);
      T.Assert (Succeeded, "Failed to queue an empty command after cancelling");
      Q.Cancel_Command;
      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("Cancel_Command should drop a queued empty command");
      else
         null;
      end select;
      Q.Try_Set_Command ("G28", 10, Succeeded);
      T.Assert (Succeeded, "A cancelled empty command should not block the next command");
      Q.Cancel_Command;
   end Test_Empty_Command;

   procedure Test_Claim (T : in out Trendy_Test.Operation'Class) is
      use type Machine_Control.Submission_Result;
   begin
      T.Register;

      Succeeded  : Boolean;
      Submission : File_Submission_Result;
      Filename   : constant String := Prunt.Next_Test_Filename;
      File       : Mockable.Text_IO.File_Type;
      Feedrate   : constant Machine_Control.Request := (Kind => Machine_Control.Feedrate_Scale_Request, Scale => 1.5);
      Result     : Machine_Control.Submission_Result;
      Q          : Queue;
      Line       : Virtual_String;
      Source     : Queue_Item_Source;
      Item_End   : Boolean;
      Stopped    : Boolean;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1");
      File.Close;

      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (Succeeded, "An idle queue can be claimed");
      T.Assert (Q.Claim_Reason = "Calibrating", "The claim keeps its reason");

      Q.Try_Claim ("Another", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded and then Q.Claim_Reason = "Calibrating", "A claimed queue cannot be claimed again");

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "A claimed queue rejects files");
      Q.Try_Set_File ("no_such_file_while_claimed", Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "A claimed queue does not try to open a file");
      Q.Try_Set_Command ("G28", 1, Succeeded);
      T.Assert (not Succeeded, "A claimed queue rejects commands");
      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "A claimed queue rejects estimates");
      Q.Try_Set_Control (Feedrate, 1, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Queue_Claimed, "A claimed queue rejects even live control requests");

      Q.Cancel_All;
      T.Assert (Q.Claim_Reason = "Calibrating", "Cancelling does not end a claim");

      Q.Release_Claim;
      T.Assert (Q.Claim_Reason = "", "A released claim has no reason");
      Q.Try_Set_Command ("G28", 2, Succeeded);
      T.Assert (Succeeded, "A released queue accepts commands again");

      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded, "A queue with a command waiting cannot be claimed");
      Q.Cancel_Command;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "A released queue accepts files again");
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded, "A queue with a file running cannot be claimed");
      Q.Cancel_File;

      Q.Try_Set_Control (Feedrate, 3, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Accepted, "A released queue accepts control requests again");
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded, "A queue with a control request waiting cannot be claimed");
      Q.Cancel_All;

      --  The consumer may still queue motion for the last item it took, as when retrying its line, even though the
      --  queue no longer holds that item.
      Q.Try_Set_Command ("G28", 4, Succeeded);
      Q.Get_Next_Line (Line, Source, Item_End, Stopped);
      T.Assert (Q.Get_Current_Command = "" and then not Stopped, "The command has been taken");
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded, "A queue whose consumer has not finished its last item cannot be claimed");
      Q.Cancel_All;
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded, "Cancelling does not finish the consumer's item");
      Q.Finish_Item;
      --  The consumer has only queued the command's motion, which may still run, as may a heater wait.
      Q.Try_Claim ("Calibrating", Still_Running'Access, Succeeded);
      T.Assert
        (not Succeeded and then Q.Claim_Reason = "", "A queue is not claimed while the G-code it handed out runs");
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (Succeeded, "A queue can be claimed once its consumer has finished the item and it has run");
      Q.Release_Claim;

      Q.Try_Set_Command ("G28", 5, Succeeded);
      Q.Get_Next_Line (Line, Source, Item_End, Stopped);
      Q.Reset_Stop_Request;
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (Succeeded, "An item that a stopped consumer left unfinished is forgotten between runs");
      Q.Release_Claim;
   end Test_Claim;

   procedure Test_Conflicts (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Succeeded  : Boolean;
      Submission : File_Submission_Result;
      Filename   : constant String := Prunt.Next_Test_Filename;
      File       : Mockable.Text_IO.File_Type;
      Q          : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1");
      File.Close;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Setup failed");

      Q.Try_Set_File ("other.gcode", Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "Should fail to set file when file active");

      Q.Try_Set_Command ("G28", 1, Succeeded);
      T.Assert (not Succeeded, "Should fail to set command when file active");

      Q.Cancel_File;
      Q.Try_Set_Command ("G28", 2, Succeeded);
      T.Assert (Succeeded, "Try_Set_Command failed");

      Q.Try_Set_Command ("G29", 3, Succeeded);
      T.Assert (not Succeeded, "Should fail to set command when command active");

      Q.Cancel_Command;
   end Test_Conflicts;

   procedure Test_Empty_File_Ends (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Submission  : File_Submission_Result;
      Filename    : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Reader      : Line_Reader;
      Q           : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Close;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue empty file");

      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Assert (Line.Is_Empty, "An empty file has an empty final line");
         T.Assert (Source.Kind = File_Item, "Wrong item kind for an empty file");
         T.Assert (Source.File_Name = +Filename, "The final line of an empty file names it");
         T.Assert (Source.Line_Number = 0, "The final line of an empty file is line 0");
         T.Assert (End_Of_Item, "An empty file ends its item");
         T.Assert (not Stopped, "An empty file should not stop the queue");
      else
         T.Fail ("An empty file should end instead of blocking");
      end select;

      T.Assert (Q.Get_Current_File = "", "An empty file should be closed once it ends");
      Q.Take_Estimate_Reader (Reader);
      T.Assert
        (Is_Open (Reader) and then End_Of_File (Reader), "An empty file's estimate reader is handed over at its end");
      Close (Reader);

      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("Nothing should follow the end of an empty file");
      else
         null;
      end select;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "A file may be queued after an empty file ends");
      Q.Cancel_File;
   end Test_Empty_File_Ends;

   procedure Test_Exception_In_Try_Set_File (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Submission : File_Submission_Result;
      Q          : Queue;

      Q.Try_Set_File ("/tmp/prunt_tests/nonexistent_file_e2wrqkjlofdsa8u9erqfwij", Not_Running'Access, Submission);
      T.Assert (Submission = File_Open_Failed, "A file that can not be opened is told apart from a busy queue");
      T.Assert (Q.Get_Current_File = "", "A file that failed to open should not be reported as running");
   end Test_Exception_In_Try_Set_File;

   procedure Test_Execution_Order (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q           : Queue;
      Succeeded   : Boolean;
      Submission  : File_Submission_Result;
      Filename    : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("FILE_LINE_1");
      File.Put_Line ("FILE_LINE_2");
      File.Close;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");

      Q.Try_Set_Command ("CMD_FAIL", 1, Succeeded);
      T.Assert (not Succeeded, "Should not be able to queue command while file is active");

      Q.Cancel_File;

      Q.Try_Set_Command ("CMD_1", 2, Succeeded);
      T.Assert (Succeeded, "Failed to queue command");

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file over command");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "FILE_LINE_1");
      T.Assert (Source.Kind = File_Item, "First item should be a file");
      T.Assert (Source.File_Name = +Filename, "First line should retain its filename");
      T.Assert (Source.Line_Number = 1, "First line should have line number 1");
      T.Assert (not End_Of_Item, "First file line should not end the item");
      T.Assert (not Stopped, "File line should not stop the queue");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "FILE_LINE_2");
      T.Assert (Source.Kind = File_Item, "Second item should still be a file");
      T.Assert (Source.File_Name = +Filename, "Final line should retain its filename");
      T.Assert (Source.Line_Number = 2, "Final line should have line number 2");
      T.Assert (End_Of_Item, "Last file line should end the item");
      T.Assert (not Stopped, "File line should not stop the queue");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "CMD_1");
      T.Assert (Source.Kind = Command_Item, "Last item should be a direct command");
      T.Assert (Source.Command_ID = 2, "Last item should retain its command ID");
      T.Assert (End_Of_Item, "Direct command should end the item");
      T.Assert (not Stopped, "Command should not stop the queue");

      T.Assert (Q.Get_Current_Command = "", "Command should be cleared");
      T.Assert (Q.Get_Current_File = "", "File should be cleared");
   end Test_Execution_Order;

   procedure Test_File_Queue_Success (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q        : Queue;
      Filename : constant String := Prunt.Next_Test_Filename;
      File     : Mockable.Text_IO.File_Type;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X10");
      File.Put_Line ("G1 Y10");
      File.Close;

      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");
      T.Assert (Q.Get_Current_File = +Filename, "Current file not set");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "G1 X10", "Wrong first line");
      T.Assert (Source.Kind = File_Item, "Wrong item kind for first line");
      T.Assert (not End_Of_Item, "First file line should not end the item");
      T.Assert (not Stopped, "File line should not stop the queue");
      T.Assert (Q.Get_Current_File = +Filename, "Current file cleared too early");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "G1 Y10", "Wrong second line");
      T.Assert (Source.Kind = File_Item, "Wrong item kind for second line");
      T.Assert (Source.File_Name = +Filename, "Final line should retain its filename");
      T.Assert (Source.Line_Number = 2, "Final line should retain its line number");
      T.Assert (End_Of_Item, "Second file line should end the item");
      T.Assert (not Stopped, "File line should not stop the queue");

      T.Assert (Q.Get_Current_File = "", "Current file should be cleared after last line");
   end Test_File_Queue_Success;

   procedure Test_File_Item_Boundary_With_Trailing_Comments (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q           : Queue;
      Filename    : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X10");
      File.Put_Line ("; trailing comment");
      File.Put_Line ("");
      File.Close;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "G1 X10", "Wrong motion line");
      T.Assert (Source.Kind = File_Item, "Wrong item kind for first line");
      T.Assert (not End_Of_Item, "First line should not end the item");
      T.Assert (not Stopped, "Motion line should not stop the queue");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "; trailing comment", "Wrong comment line");
      T.Assert (Source.Kind = File_Item, "Wrong item kind for comment line");
      T.Assert (not End_Of_Item, "Comment line should not end the item when a blank line follows");
      T.Assert (not Stopped, "Comment line should not stop the queue");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line.Is_Empty, "Wrong blank line");
      T.Assert (Source.Kind = File_Item, "Wrong item kind for blank line");
      T.Assert (End_Of_Item, "Blank line should still carry the file boundary");
      T.Assert (not Stopped, "Blank line should not stop the queue");
   end Test_File_Item_Boundary_With_Trailing_Comments;

   procedure Test_Stop_Waiting (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q           : Queue;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;

      Q.Stop_Waiting;
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);

      T.Assert (Stopped, "Stop_Waiting should wake Get_Next_Line");
      T.Assert (Line.Is_Empty, "Stopped wakeup should not return a line");
      T.Assert (not End_Of_Item, "Stopped wakeup should not report an item boundary");

      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("Barrier should be closed after the stop request is consumed");
      else
         null;
      end select;
   end Test_Stop_Waiting;

   procedure Test_Line_Reader (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filename : constant String := Prunt.Next_Test_Filename;
      File     : Mockable.Text_IO.File_Type;
      Reader   : Line_Reader;
      Line     : Virtual_String;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X1");
      File.Put_Line ("");
      File.Put_Line ("M104 S200");
      File.Close;

      Open (Reader, +Filename);
      T.Assert (Line_Number (Reader) = 0 and then Bytes_Read (Reader) = 0, "A new reader is before the first line");
      T.Assert (File_Size (Reader) = 17, "The size counts one byte for each line terminator");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 X1" and then Line_Number (Reader) = 1, "Lines are numbered from 1");
      Read_Line (Reader, Line);
      T.Assert (Line = "" and then Line_Number (Reader) = 2, "Empty lines are read and counted");
      Read_Line (Reader, Line);
      T.Assert
        (Line = "M104 S200" and then Line_Number (Reader) = 3 and then Bytes_Read (Reader) = 17
         and then End_Of_File (Reader),
         "The last line ends the file");

      Rewind (Reader);
      T.Assert (Line_Number (Reader) = 0 and then Bytes_Read (Reader) = 0, "Rewinding goes back before line 1");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 X1" and then Line_Number (Reader) = 1, "A rewound reader reads the file again");

      declare
         Target : Line_Reader;
      begin
         Move (Source => Reader, Target => Target);
         T.Assert (not Is_Open (Reader) and then Line_Number (Reader) = 0, "Moving a reader leaves the source closed");
         T.Assert (Is_Open (Target) and then Line_Number (Target) = 1, "Moving a reader keeps its position");
         Read_Line (Target, Line);
         T.Assert (Line = "" and then Line_Number (Target) = 2, "A moved reader reads on from its position");

         Open (Reader, +Filename);
         Move (Source => Reader, Target => Target);
         T.Assert
           (Is_Open (Target) and then Line_Number (Target) = 0 and then not Is_Open (Reader),
            "Moving onto an open reader replaces its file");
         Move (Source => Target, Target => Target);
         T.Assert (Is_Open (Target), "Moving a reader onto itself keeps it open");
         Move (Source => Target, Target => Reader);
         T.Assert (Is_Open (Reader) and then not Is_Open (Target), "A reader can be moved back");
      end;

      Close (Reader);
      T.Assert (not Is_Open (Reader) and then Line_Number (Reader) = 0, "Closing goes back to line 0");
      Close (Reader);
      T.Assert (not Is_Open (Reader), "Closing a closed reader does nothing");
   end Test_Line_Reader;

   procedure Test_Line_Reader_Ill_Formed_UTF_8 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filename : constant String := Prunt.Next_Test_Filename;
      File     : Mockable.Text_IO.File_Type;
      Reader   : Line_Reader;
      Line     : Virtual_String;

      --  A degree sign in Latin-1, as some slicers write it.
      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X1");
      File.Put_Line ("; 200 " & Character'Val (16#B0#) & "C");
      File.Put_Line ("G1 X2");
      File.Close;

      Open (Reader, +Filename);
      Read_Line (Reader, Line);
      begin
         Read_Line (Reader, Line);
         T.Fail ("A Latin-1 byte is not valid UTF-8");
      exception
         when E : Line_Read_Error =>
            T.Assert
              (Ada.Exceptions.Exception_Message (E) = "the line is not valid UTF-8", "Wrong reason for the failure");
      end;
      T.Assert (Line_Number (Reader) = 2, "The line that could not be read is counted");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 X2" and then Line_Number (Reader) = 3, "The reader can go on past an ill-formed line");
      Close (Reader);
   end Test_Line_Reader_Ill_Formed_UTF_8;

   procedure Test_Unreadable_Line_Ends_File (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Later_Name  : constant String := Prunt.Next_Test_Filename;
      First_Name  : constant String := Prunt.Next_Test_Filename;
      Bad_Line    : constant String := "; " & Character'Val (16#E9#);
      File        : Mockable.Text_IO.File_Type;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Reader      : Line_Reader;
      Q           : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Later_Name);
      File.Put_Line ("G1 X1");
      File.Put_Line (Bad_Line);
      File.Put_Line ("G1 X2");
      File.Close;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, First_Name);
      File.Put_Line (Bad_Line);
      File.Put_Line ("G1 X2");
      File.Close;

      --  A line that can not be read ends the file there, with the reason, instead of raising out of the queue.
      Q.Try_Set_File (+Later_Name, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert
        (Source.Kind = File_Item and then Line = "G1 X1" and then Source.Read_Failure.Is_Empty and then not End_Of_Item,
         "The line before the ill-formed one is read");
      Q.Take_Estimate_Reader (Reader);
      Close (Reader);

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert
        (Source.Kind = File_Item and then Source.File_Name = +Later_Name and then Source.Line_Number = 2,
         "The failure names the line that could not be read");
      T.Assert (Source.Read_Failure = "the line is not valid UTF-8", "The failure says why");
      T.Assert (Line.Is_Empty and then End_Of_Item and then not Stopped, "The failure ends the file");
      T.Assert (Q.Get_Current_File = "", "The file is closed at the failure");

      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("Nothing of the file should follow the failure");
      else
         null;
      end select;

      --  The consumer starts tracking a file at its first line, so a failure there still hands over the estimate
      --  reader.
      Q.Try_Set_File (+First_Name, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "A file may be queued after one that could not be read");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert
        (Source.Kind = File_Item
         and then Source.Line_Number = 1
         and then Source.Read_Failure = "the line is not valid UTF-8"
         and then End_Of_Item,
         "The first line can fail too");
      Q.Take_Estimate_Reader (Reader);
      T.Assert (Is_Open (Reader), "A file that fails at its first line hands over its estimate reader");
      Close (Reader);
   end Test_Unreadable_Line_Ends_File;

   procedure Test_Estimate_Reader (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q           : Queue;
      Filename    : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Reader      : Line_Reader;
      Second      : Line_Reader;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X10");
      File.Put_Line ("G1 Y10");
      File.Put_Line ("G1 Z10");
      File.Close;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");
      Q.Take_Estimate_Reader (Reader);
      T.Assert (not Is_Open (Reader), "The estimate reader is only handed over with the first line");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      Q.Take_Estimate_Reader (Reader);
      T.Assert (Is_Open (Reader), "The file is opened a second time for estimates");
      Q.Take_Estimate_Reader (Second);
      T.Assert (not Is_Open (Second), "The estimate reader is handed over once");

      Read_Line (Reader, Line);
      T.Assert (Line = "G1 X10", "The estimate reader starts at the first line");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 Y10", "The estimate reader reads the second line");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 Z10" and then Line_Number (Reader) = 3, "The estimate reader reads on its own");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert
        (Line = "G1 Y10" and then Source.Line_Number = 2,
         "The queue's position is independent of the estimate reader");
      Close (Reader);
      T.Assert (not Is_Open (Reader), "Closing releases the reader");

      Q.Cancel_File;
      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file again");
      Q.Cancel_File;
      Q.Take_Estimate_Reader (Reader);
      T.Assert (not Is_Open (Reader), "Cancelling a file closes an estimate reader that was not handed over");

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file a third time");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      Q.Cancel_All;
      Q.Take_Estimate_Reader (Reader);
      T.Assert
        (not Is_Open (Reader), "Cancelling a file closes an estimate reader that was handed over but not taken");
   end Test_Estimate_Reader;

   procedure Write_Replaceable_File (Filename : String; Replacement : Boolean) is
      File : Mockable.Text_IO.File_Type;
   begin
      if Mockable.Directories.Exists (Filename) then
         --  As an upload replaces it: the name goes to another file, and readers of the old one keep it.
         Mockable.Directories.Delete_File (Filename);
      end if;
      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      if Replacement then
         File.Put_Line ("M117 replaced");
      else
         File.Put_Line ("G1 X10");
         File.Put_Line ("G1 Y10");
      end if;
      File.Close;
   end Write_Replaceable_File;

   procedure Test_Readers_Keep_Replaced_File (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filename    : constant String := Prunt.Next_Test_Filename;
      Q           : Queue;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      First       : Line_Reader;
      Second      : Line_Reader;

      Write_Replaceable_File (Filename, Replacement => False);
      Open (First, +Filename);
      Write_Replaceable_File (Filename, Replacement => True);
      Open_Again (Second, First);
      T.Assert
        (File_Size (First) = 14 and then File_Size (Second) = 14,
         "Both readers have the size of the file that the first opened");
      Read_Line (Second, Line);
      T.Assert (Line = "G1 X10", "A second reader reads the file the first opened, not the file now at its name");
      Read_Line (First, Line);
      T.Assert (Line = "G1 X10", "The first reader keeps reading its file");
      Read_Line (Second, Line);
      T.Assert (Line = "G1 Y10" and then End_Of_File (Second), "The second reader has its own position");
      Close (First);
      Close (Second);

      Write_Replaceable_File (Filename, Replacement => False);
      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");
      Write_Replaceable_File (Filename, Replacement => True);
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "G1 X10" and then not End_Of_Item, "The queue reads the file it opened");
      Q.Take_Estimate_Reader (First);
      Read_Line (First, Line);
      T.Assert
        (Line = "G1 X10" and then File_Size (First) = 14, "The estimate reader reads the file that the queue opened");
      Q.Cancel_All;
   end Test_Readers_Keep_Replaced_File;

   procedure Test_File_Refused_While_Previous_Runs (T : in out Trendy_Test.Operation'Class) is
      use type Machine_Control.Submission_Result;
   begin
      T.Register;

      First_Name  : constant String := Prunt.Next_Test_Filename;
      Second_Name : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Q           : Queue;
      Succeeded   : Boolean;
      Submission  : File_Submission_Result;
      Result      : Machine_Control.Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Reader      : Line_Reader;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, First_Name);
      File.Put_Line ("G4 P60000");
      File.Close;
      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Second_Name);
      File.Put_Line ("G1 X10");
      File.Close;

      Q.Try_Set_File (+First_Name, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue the first file");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (End_Of_Item and then Q.Get_Current_File = "", "The only line of the first file closes it");

      --  The consumer has not tracked the first file yet, so nothing outside the queue knows that it runs.
      Q.Try_Set_File (+Second_Name, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "No file is queued while the last one is starting");
      Q.Try_Set_Control ((Kind => Machine_Control.Motors_Off_Request), 1, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Gcode_Busy, "No control request is queued while a file is starting");
      Q.Try_Set_Estimate (+Second_Name, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "No estimate is queued while a file is starting");
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (not Succeeded, "The queue is not claimed while a file is starting");

      --  Once the consumer tracks the file, it says that the file runs until its motion has.
      Q.Take_Estimate_Reader (Reader);
      Close (Reader);
      Q.Try_Set_File (+Second_Name, Still_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "No file is queued while the last one still runs");

      --  The consumer finishes the last line once it has queued its motion, well before that motion has run.
      Q.Finish_Item;
      Q.Try_Claim ("Calibrating", Still_Running'Access, Succeeded);
      T.Assert (not Succeeded and then Q.Claim_Reason = "", "The queue is not claimed while the last file still runs");
      Q.Try_Claim ("Calibrating", Not_Running'Access, Succeeded);
      T.Assert (Succeeded, "The queue is claimed once the last file has run");
      Q.Release_Claim;

      Q.Try_Set_File (+Second_Name, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "A file is queued once the last one has run");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      Q.Cancel_All;
      Q.Try_Set_File (+First_Name, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Cancelling ends the start of a file");
      Q.Cancel_All;
   end Test_File_Refused_While_Previous_Runs;

   procedure Test_Estimate_Reader_Of_One_Line_File (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q           : Queue;
      Short_Name  : constant String := Prunt.Next_Test_Filename;
      Long_Name   : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Reader      : Line_Reader;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Short_Name);
      File.Put_Line ("G1 X10");
      File.Close;
      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Long_Name);
      File.Put_Line ("G1 Y10");
      File.Put_Line ("G1 Z10");
      File.Close;

      Q.Try_Set_File (+Short_Name, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue the one-line file");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Line = "G1 X10" and then End_Of_Item, "The only line ends the file");

      --  The file has ended, but it is starting until the consumer takes its reader.
      Q.Try_Set_File (+Long_Name, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "No file is queued while a file that ended with its first line is starting");
      Q.Take_Estimate_Reader (Reader);
      T.Assert (Is_Open (Reader), "The reader of a file that ended with its first line is kept");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 X10", "The kept reader is that of the file whose line was returned");
      Q.Try_Set_File (+Long_Name, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "A file may be queued once the one-line file has ended and started");
      Q.Take_Estimate_Reader (Reader);
      T.Assert (not Is_Open (Reader), "The next file's reader waits for its first line, and taking closes the last");

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      Q.Take_Estimate_Reader (Reader);
      T.Assert (Is_Open (Reader), "The next file's reader is handed over with its first line");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 Y10", "The next file's reader reads that file");
      Close (Reader);
      Q.Cancel_File;
   end Test_Estimate_Reader_Of_One_Line_File;

   procedure Test_Estimate_Item (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q           : Queue;
      Filename    : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Succeeded   : Boolean;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Reader      : Line_Reader;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X10");
      File.Close;

      Q.Try_Set_Estimate (+"no_such_file_for_an_estimate", Not_Running'Access, Submission);
      T.Assert (Submission = File_Open_Failed, "A file that can not be opened is told apart from a busy queue");

      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "An idle queue accepts an estimate");
      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "Only one estimate is queued at a time");
      Q.Try_Set_Estimate (+"no_such_file_for_an_estimate", Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "A busy queue does not try to open the file");
      Q.Take_Pending_Estimate (Reader);
      T.Assert (not Is_Open (Reader), "The reader is only handed over once Get_Next_Line has returned the estimate");

      Q.Try_Set_Command (+"G28", 7, Succeeded);
      T.Assert (Succeeded, "A command may be queued after an estimate");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert
        (Source.Kind = Estimate_Item
         and then Source.File_Name = +Filename
         and then End_Of_Item
         and then not Stopped
         and then Line = "",
         "The estimate comes before anything queued after it, without a line");
      Q.Take_Pending_Estimate (Reader);
      T.Assert (Is_Open (Reader), "The estimate's reader is handed over");
      Read_Line (Reader, Line);
      T.Assert (Line = "G1 X10", "The estimate reader starts at the first line");
      Close (Reader);

      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Source.Kind = Command_Item and then Line = "G28", "The command follows the estimate");

      --  The queue no longer holds a command once it has handed it out, but it may still run, such as a long dwell.
      Q.Try_Set_Command (+"G4 S60", 8, Succeeded);
      T.Assert (Succeeded, "Failed to queue command");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Source.Kind = Command_Item and then Line = "G4 S60", "The dwell is handed out");
      Q.Finish_Item;
      Q.Try_Set_Estimate (+Filename, Still_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "An estimate is refused while G-code that was handed out still runs");
      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("A refused estimate is not queued");
      else
         null;
      end select;

      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");
      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "An estimate is refused while a file is queued");
      Q.Cancel_All;

      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "An idle queue accepts an estimate again");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      Q.Cancel_All;
      Q.Take_Pending_Estimate (Reader);
      T.Assert (not Is_Open (Reader), "Cancelling closes an estimate that was not taken");
      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "A cancelled estimate does not block the next");
      Q.Cancel_All;
   end Test_Estimate_Item;

   procedure Test_Control_Item (T : in out Trendy_Test.Operation'Class) is
      use type Machine_Control.Request_Kind;
      use type Machine_Control.Submission_Result;
   begin
      T.Register;

      Jog         : constant Machine_Control.Request :=
        (Kind => Machine_Control.Jog_Request, Axis => X_Axis, Distance => 1.0 * mm, Feedrate => 10.0 * mm / s);
      Motors_Off  : constant Machine_Control.Request := (Kind => Machine_Control.Motors_Off_Request);
      Filename    : constant String := Prunt.Next_Test_Filename;
      File        : Mockable.Text_IO.File_Type;
      Result      : Machine_Control.Submission_Result;
      Succeeded   : Boolean;
      Submission  : File_Submission_Result;
      Line        : Virtual_String;
      Source      : Queue_Item_Source;
      Stale       : Queue_Item_Source;
      End_Of_Item : Boolean;
      Stopped     : Boolean;
      Reader      : Line_Reader;
      Q           : Queue;

      Mockable.Text_IO.Create (File, Mockable.Text_IO.Out_File, Filename);
      File.Put_Line ("G1 X1");
      File.Put_Line ("G1 X2");
      File.Close;

      --  An idle queue takes one request at a time and hands it out with its ID and no line.
      Q.Try_Set_Control (Jog, 7, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Accepted, "An idle queue accepts a jog");
      Q.Try_Set_Control (Motors_Off, 8, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Control_Busy, "A second request waits for the first to start");
      Q.Try_Set_Estimate (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = Queue_Busy, "An estimate is refused while a request is queued");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (not Stopped and then Source.Kind = Control_Item, "The request is handed out");
      T.Assert (Source.Request_ID = 7 and then Source.Request.Kind = Machine_Control.Jog_Request, "Wrong request");
      T.Assert (Source.Request.Distance = 1.0 * mm, "The request is handed out as it was queued");
      T.Assert (Line = "" and then End_Of_Item and then not Source.Beside_File, "A request has no line or file");
      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("A request is handed out once");
      else
         null;
      end select;

      --  A queued command keeps its place ahead of a later request.
      Q.Try_Set_Command ("G28", 1, Succeeded);
      T.Assert (Succeeded, "Failed to queue command");
      Q.Try_Set_Control (Motors_Off, 8, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Control_Busy, "A request waits for a queued command to start");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Source.Kind = Command_Item, "The command comes first");

      --  The queue no longer holds a command once it has handed it out, but it may still run, such as a long dwell.
      Q.Finish_Item;
      Q.Try_Set_Control (Motors_Off, 8, Still_Running'Access, Result);
      T.Assert
        (Result = Machine_Control.Machine_Busy, "A request is refused while a command that was handed out still runs");
      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("A refused request is not queued");
      else
         null;
      end select;

      --  While a file is open, no request is accepted.
      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue file");
      Q.Try_Set_Control (Jog, 9, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Gcode_Busy, "A jog is refused while a file is queued");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Source.Kind = File_Item and then Line = "G1 X1", "Wrong first file line");
      Q.Take_Estimate_Reader (Reader);
      Close (Reader);
      Q.Try_Set_Control (Motors_Off, 10, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Gcode_Busy, "Motors off is refused while a file runs");
      Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
      T.Assert (Source.Kind = File_Item and then Line = "G1 X2" and then End_Of_Item, "The file goes on");

      --  A file set while an accepted request waits comes after it, and the request says so.
      Q.Try_Set_Control (Jog, 11, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Accepted, "A jog is accepted once the file has been read");
      Q.Try_Set_File (+Filename, Not_Running'Access, Submission);
      T.Assert (Submission = File_Queued, "Failed to queue the file again");
      Q.Get_Next_Line (Line, Stale, End_Of_Item, Stopped);
      T.Assert
        (Stale.Kind = Control_Item and then Stale.Request_ID = 11 and then Stale.Beside_File,
         "A request that a file was set behind is handed out first, beside the file");
      Q.Cancel_All;

      --  Cancelling drops a queued request and makes a handed out one stale.
      T.Assert (Q.Line_Is_Stale (Stale), "A request handed out before Cancel_All is stale");
      Q.Try_Set_Control (Motors_Off, 12, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Accepted, "Failed to queue a request after cancelling");
      Q.Cancel_All;
      select
         Q.Get_Next_Line (Line, Source, End_Of_Item, Stopped);
         T.Fail ("Cancel_All drops a queued request");
      else
         null;
      end select;
      Q.Try_Set_Control (Motors_Off, 13, Not_Running'Access, Result);
      T.Assert (Result = Machine_Control.Accepted, "A cancelled request does not block the next");
      Q.Cancel_All;
   end Test_Control_Item;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Barrier_False'Unrestricted_Access,
         Test_Cancel_All'Unrestricted_Access,
         Test_Cancel_All_Makes_Dequeued_Lines_Stale'Unrestricted_Access,
         Test_Cancel_Command'Unrestricted_Access,
         Test_Cancel_File'Unrestricted_Access,
         Test_Cancel_File_No_File'Unrestricted_Access,
         Test_Claim'Unrestricted_Access,
         Test_Command_Queue_Success'Unrestricted_Access,
         Test_Conflicts'Unrestricted_Access,
         Test_Control_Item'Unrestricted_Access,
         Test_Empty_Command'Unrestricted_Access,
         Test_Empty_File_Ends'Unrestricted_Access,
         Test_Exception_In_Try_Set_File'Unrestricted_Access,
         Test_Execution_Order'Unrestricted_Access,
         Test_File_Queue_Success'Unrestricted_Access,
         Test_File_Item_Boundary_With_Trailing_Comments'Unrestricted_Access,
         Test_Line_Reader'Unrestricted_Access,
         Test_Line_Reader_Ill_Formed_UTF_8'Unrestricted_Access,
         Test_Unreadable_Line_Ends_File'Unrestricted_Access,
         Test_Estimate_Reader'Unrestricted_Access,
         Test_Readers_Keep_Replaced_File'Unrestricted_Access,
         Test_File_Refused_While_Previous_Runs'Unrestricted_Access,
         Test_Estimate_Reader_Of_One_Line_File'Unrestricted_Access,
         Test_Estimate_Item'Unrestricted_Access,
         Test_Stop_Waiting'Unrestricted_Access];
   end All_Tests;

end Prunt.Gcode_Queues.Test;
