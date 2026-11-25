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

package body Prunt.WebSocket_Broadcasts.Test is

   pragma Extensions_Allowed (On);

   use Ada.Strings.Unbounded;

   subtype Test_Queue is Queue (Dispensable_Size_Limit => 1_000, Size_Limit => 3_000);

   Notice_Entry_Size : constant := Entry_Overhead + Notice_Size;

   function Text (Fill : Character; Length : Natural) return String
   is ([1 .. Length => Fill]);

   function Entry_Size (Length : Natural) return Natural
   is (Entry_Overhead + Length);

   procedure Take_Message (T : in out Trendy_Test.Operation'Class; Q : in out Queue; Expected : String) is
      Next : Item;
   begin
      T.Assert (not Q.Is_Empty, "Expected a message, but the queue is empty");
      Q.Take (Next);
      T.Assert (Next.Kind = Literal, "Expected a message, but took " & Next.Kind'Image);
      T.Assert
        (To_String (Next.Text) = Expected,
         "Took a message of length"
         & Ada.Strings.Unbounded.Length (Next.Text)'Image
         & " instead of one of length"
         & Expected'Length'Image);
   end Take_Message;

   procedure Take_Notice
     (T                : in out Trendy_Test.Operation'Class;
      Q                : in out Queue;
      Kind             : Item_Kind;
      Dropped          : Natural;
      Command          : Gcode_Command_ID := Gcode_Command_ID'First)
   is
      Next : Item;
   begin
      T.Assert (not Q.Is_Empty, "Expected a notice, but the queue is empty");
      Q.Take (Next);
      T.Assert (Next.Kind = Kind, "Expected " & Kind'Image & ", but took " & Next.Kind'Image);
      T.Assert (Next.Dropped = Dropped, "Expected" & Dropped'Image & " dropped, got" & Next.Dropped'Image);
      if Kind = Output_Notice then
         T.Assert (Next.Command = Command, "Expected a notice for" & Command'Image & ", got" & Next.Command'Image);
      end if;
   end Take_Notice;

   procedure Test_Clear (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;

      Q.Push_Log (Text ('a', 900), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Log ("b", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (3, "c", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Wizard_State ("d", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Start_Time (Overflowed);
      T.Assert (not Overflowed);

      Q.Clear;
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);

      --  Nothing that was cleared is still taken as queued.
      Q.Push_Wizard_State ("e", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Start_Time (Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Log (Text ('f', 500), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Log (Text ('g', 10), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (3, "h", Overflowed);
      T.Assert (not Overflowed);

      Take_Message (T, Q, "e");
      Take_Notice (T, Q, Start_Time, Dropped => 0);
      Take_Message (T, Q, Text ('f', 500));
      Take_Notice (T, Q, Log_Notice, Dropped => 1);
      Take_Notice (T, Q, Output_Notice, Dropped => 1, Command => 3);
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);
   end Test_Clear;

   procedure Test_Dropped_Count_Saturates (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;

      Q.Push_Log (Text ('a', 900), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Log ("b", Overflowed);
      T.Assert (not Overflowed);
      Q.Items (Q.Log_Notice).Dropped := Natural'Last;
      Q.Push_Log ("c", Overflowed);
      T.Assert (not Overflowed);
      Take_Message (T, Q, Text ('a', 900));
      Take_Notice (T, Q, Log_Notice, Dropped => Natural'Last);
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);
   end Test_Dropped_Count_Saturates;

   procedure Test_Log_Dropped_Past_Dispensable_Limit (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;

      Q.Push_Log (Text ('a', 800), Overflowed);
      T.Assert (not Overflowed and then Q.Size = Entry_Size (800));

      --  Past the dispensable limit, so dropped and counted in a new notice.
      Q.Push_Log (Text ('b', 100), Overflowed);
      T.Assert (not Overflowed and then Q.Size = Entry_Size (800) + Notice_Entry_Size, "Size is" & Q.Size'Image);

      --  Counted in the same notice, which takes no more room.
      Q.Push_Log (Text ('c', 10), Overflowed);
      T.Assert (not Overflowed and then Q.Size = Entry_Size (800) + Notice_Entry_Size, "Size is" & Q.Size'Image);

      --  What can not be dropped is still queued past the dispensable limit.
      Q.Push ("essential", Overflowed);
      T.Assert (not Overflowed);

      Take_Message (T, Q, Text ('a', 800));

      --  Now there is room again, so a short message is queued after the notice.
      Q.Push_Log (Text ('d', 10), Overflowed);
      T.Assert (not Overflowed);

      --  A long one still does not fit, and is counted in the notice that is still queued.
      Q.Push_Log (Text ('e', 700), Overflowed);
      T.Assert (not Overflowed);

      Take_Notice (T, Q, Log_Notice, Dropped => 3);
      Take_Message (T, Q, "essential");
      Take_Message (T, Q, Text ('d', 10));
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);

      --  Once the notice has been taken, a later drop queues a new one.
      Q.Push_Log (Text ('f', 900), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Log ("g", Overflowed);
      T.Assert (not Overflowed);
      Take_Message (T, Q, Text ('f', 900));
      Take_Notice (T, Q, Log_Notice, Dropped => 1);
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);

      --  A message longer than the dispensable limit is dropped even when the queue is empty.
      Q.Push_Log (Text ('h', 1_000), Overflowed);
      T.Assert (not Overflowed);
      Take_Notice (T, Q, Log_Notice, Dropped => 1);
      T.Assert (Q.Is_Empty);
   end Test_Log_Dropped_Past_Dispensable_Limit;

   procedure Test_Order_And_Size (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;

      T.Assert (Q.Is_Empty and then Q.Size = 0);

      Q.Push ("a", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Log ("bb", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (7, "ccc", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Wizard_State ("dddd", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Start_Time (Overflowed);
      T.Assert (not Overflowed);

      T.Assert
        (Q.Size = Entry_Size (1) + Entry_Size (2) + Entry_Size (3) + Entry_Size (4) + Notice_Entry_Size,
         "Size is" & Q.Size'Image);

      Take_Message (T, Q, "a");
      Take_Message (T, Q, "bb");
      Take_Message (T, Q, "ccc");
      Take_Message (T, Q, "dddd");
      Take_Notice (T, Q, Start_Time, Dropped => 0);
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);
   end Test_Order_And_Size;

   procedure Test_Output_Notices_Per_Command (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;

      Q.Push_Output (1, Text ('a', 900), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (1, "b", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (2, "c", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (1, "d", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Log ("e", Overflowed);
      T.Assert (not Overflowed);
      Q.Push ("end of 1", Overflowed);
      T.Assert (not Overflowed);
      T.Assert (Q.Size = Entry_Size (900) + 3 * Notice_Entry_Size + Entry_Size (8), "Size is" & Q.Size'Image);

      --  Each notice is where the first message it counts would have been, so before the end of its command.
      Take_Message (T, Q, Text ('a', 900));
      Take_Notice (T, Q, Output_Notice, Dropped => 2, Command => 1);
      Take_Notice (T, Q, Output_Notice, Dropped => 1, Command => 2);
      Take_Notice (T, Q, Log_Notice, Dropped => 1);
      Take_Message (T, Q, "end of 1");
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);

      --  The notices were forgotten as they were taken, so new ones are queued.
      Q.Push_Output (1, Text ('f', 900), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (1, "g", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Output (2, "h", Overflowed);
      T.Assert (not Overflowed);
      Take_Message (T, Q, Text ('f', 900));
      Take_Notice (T, Q, Output_Notice, Dropped => 1, Command => 1);
      Take_Notice (T, Q, Output_Notice, Dropped => 1, Command => 2);
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);
   end Test_Output_Notices_Per_Command;

   procedure Test_Overflow_Leaves_Queue_Unchanged (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;
      Size       : Natural;

      Q.Push (Text ('a', 2_000), Overflowed);
      T.Assert (not Overflowed);

      Q.Push (Text ('b', 900), Overflowed);
      T.Assert (Overflowed and then Q.Size = Entry_Size (2_000), "Size is" & Q.Size'Image);

      Q.Push_Log ("c", Overflowed);
      T.Assert (not Overflowed);
      Q.Push (Text ('d', 500), Overflowed);
      T.Assert (not Overflowed);
      Size := Q.Size;
      T.Assert (Size = Entry_Size (2_000) + Notice_Entry_Size + Entry_Size (500), "Size is" & Size'Image);

      --  A new notice does not fit.
      Q.Push_Output (5, "e", Overflowed);
      T.Assert (Overflowed and then Q.Size = Size, "Size is" & Q.Size'Image);

      --  The queued notice takes no more room.
      Q.Push_Log ("f", Overflowed);
      T.Assert (not Overflowed and then Q.Size = Size, "Size is" & Q.Size'Image);

      Q.Push_Start_Time (Overflowed);
      T.Assert (Overflowed and then Q.Size = Size, "Size is" & Q.Size'Image);

      Q.Push_Wizard_State (Text ('g', 10), Overflowed);
      T.Assert (Overflowed and then Q.Size = Size, "Size is" & Q.Size'Image);

      Take_Message (T, Q, Text ('a', 2_000));
      Take_Notice (T, Q, Log_Notice, Dropped => 2);
      Take_Message (T, Q, Text ('d', 500));
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);

      --  A message longer than the limit never fits.
      Q.Push (Text ('h', 3_000), Overflowed);
      T.Assert (Overflowed and then Q.Is_Empty);
   end Test_Overflow_Leaves_Queue_Unchanged;

   procedure Test_Start_Time_Not_Repeated (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;

      Q.Push_Start_Time (Overflowed);
      T.Assert (not Overflowed);
      Q.Push ("x", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Start_Time (Overflowed);
      T.Assert (not Overflowed);
      T.Assert (Q.Size = Notice_Entry_Size + Entry_Size (1), "Size is" & Q.Size'Image);

      --  The queued start time is read when it is taken, so it already stands for the later one.
      Take_Notice (T, Q, Start_Time, Dropped => 0);
      Take_Message (T, Q, "x");
      T.Assert (Q.Is_Empty);

      Q.Push_Start_Time (Overflowed);
      T.Assert (not Overflowed);
      Take_Notice (T, Q, Start_Time, Dropped => 0);
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);
   end Test_Start_Time_Not_Repeated;

   procedure Test_Wizard_State_Replaced (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Q          : Test_Queue;
      Overflowed : Boolean;

      Q.Push_Wizard_State ("w1", Overflowed);
      T.Assert (not Overflowed);
      Q.Push ("x", Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Wizard_State ("w22", Overflowed);
      T.Assert (not Overflowed);
      T.Assert (Q.Size = Entry_Size (1) + Entry_Size (3), "Size is" & Q.Size'Image);

      --  The newer state is queued after what came before it.
      Take_Message (T, Q, "x");
      Take_Message (T, Q, "w22");
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);

      --  A state that has been taken is not replaced.
      Q.Push_Wizard_State ("w3", Overflowed);
      T.Assert (not Overflowed);
      Take_Message (T, Q, "w3");
      Q.Push_Wizard_State ("w4", Overflowed);
      T.Assert (not Overflowed);
      Take_Message (T, Q, "w4");
      T.Assert (Q.Is_Empty);

      --  A replacement only has to fit in place of the state it replaces, and one that does not fit replaces nothing.
      Q.Push_Wizard_State (Text ('a', 1_000), Overflowed);
      T.Assert (not Overflowed);
      Q.Push (Text ('b', 1_800), Overflowed);
      T.Assert (not Overflowed);
      Q.Push_Wizard_State (Text ('c', 1_100), Overflowed);
      T.Assert (Overflowed and then Q.Size = Entry_Size (1_000) + Entry_Size (1_800), "Size is" & Q.Size'Image);
      Q.Push_Wizard_State (Text ('d', 1_000), Overflowed);
      T.Assert (not Overflowed and then Q.Size = Entry_Size (1_000) + Entry_Size (1_800), "Size is" & Q.Size'Image);
      Take_Message (T, Q, Text ('b', 1_800));
      Take_Message (T, Q, Text ('d', 1_000));
      T.Assert (Q.Is_Empty and then Q.Size = 0, "Size is" & Q.Size'Image);
   end Test_Wizard_State_Replaced;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Clear'Access,
         Test_Dropped_Count_Saturates'Access,
         Test_Log_Dropped_Past_Dispensable_Limit'Access,
         Test_Order_And_Size'Access,
         Test_Output_Notices_Per_Command'Access,
         Test_Overflow_Leaves_Queue_Unchanged'Access,
         Test_Start_Time_Not_Repeated'Access,
         Test_Wizard_State_Replaced'Access];
   end All_Tests;

end Prunt.WebSocket_Broadcasts.Test;
