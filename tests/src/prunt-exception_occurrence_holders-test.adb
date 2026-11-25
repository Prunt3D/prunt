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
with Ada.Exceptions.Is_Null_Occurrence;
with Ada.Strings.Fixed;
with Ada.Task_Identification;
with Ada.Task_Termination;
with System.Assertions;
with Trendy_Test; use Trendy_Test;

package body Prunt.Exception_Occurrence_Holders.Test is

   pragma Extensions_Allowed (On);

   Test_Exception  : exception;
   Other_Exception : exception;

   Degree_Sign : constant String := Character'Val (16#C2#) & Character'Val (16#B0#);
   --  UTF-8 for U+00B0. A literal would be one Latin-1 character in a source compiled with -gnatW8.

   Replacement : constant String := Character'Val (16#EF#) & Character'Val (16#BF#) & Character'Val (16#BD#);
   --  UTF-8 for U+FFFD.

   procedure Raise_And_Save (Occurrence : out Ada.Exceptions.Exception_Occurrence; Ex : Ada.Exceptions.Exception_Id) is
   begin
      Ada.Exceptions.Raise_Exception (Ex);
   exception
      when E : others =>
         Ada.Exceptions.Save_Occurrence (Occurrence, E);
   end Raise_And_Save;

   procedure Raise_With_Message (Occurrence : out Ada.Exceptions.Exception_Occurrence; Message : String) is
   begin
      raise Test_Exception with Message;
   exception
      when E : others =>
         Ada.Exceptions.Save_Occurrence (Occurrence, E);
   end Raise_With_Message;

   function Raises_On_Conversion (Item : String) return Boolean is
      Ignored : Virtual_String;
   begin
      Ignored := Conversions.To_Virtual_String (Item);
      return False;
   exception
      when Constraint_Error =>
         return True;
   end Raises_On_Conversion;

   procedure Test_Enter_When_Fatal_Set (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_And_Save (Occurrence, Test_Exception'Identity);

      declare
         task Waiter is
            entry Done;
         end Waiter;

         task body Waiter is
         begin
            Holder.Enter_When_Fatal_Set;
            select
               accept Done;
            or
               terminate;
            end select;
         end Waiter;
      begin
         delay 0.1;
         Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
         select
            Waiter.Done;
         or
            delay 5.0;
            T.Fail ("Timed out waiting for Enter_When_Fatal_Set");
         end select;
      end;
   end Test_Enter_When_Fatal_Set;

   procedure Test_UTF_8_Text (T : in out Trendy_Test.Operation'Class) is
      Well_Formed : constant String := "Hotend at 300" & Degree_Sign & "C";
      Ill_Formed  : constant String := "No reply " & Character'Val (16#FF#) & ", cut " & Character'Val (16#C2#);
   begin
      T.Register;

      T.Assert (UTF_8_Text ("").Is_Empty, "Empty text stays empty");
      T.Assert
        (UTF_8_Text (Well_Formed) = Conversions.To_Virtual_String (Well_Formed),
         "Well-formed text is converted unchanged");
      T.Assert (Raises_On_Conversion (Ill_Formed), "The text is ill-formed UTF-8");
      T.Assert
        (Conversions.To_UTF_8_String (UTF_8_Text (Ill_Formed)) = "No reply " & Replacement & ", cut " & Replacement,
         "A raw byte and a truncated character at the end are each replaced");
   end Test_UTF_8_Text;

   procedure Test_Exception_Information_Text_Keeps_Well_Formed (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_With_Message (Occurrence, "Hotend at 300" & Degree_Sign & "C");

      T.Assert
        (Exception_Information_Text (Occurrence)
         = Conversions.To_Virtual_String (Ada.Exceptions.Exception_Information (Occurrence)),
         "Well-formed text is converted unchanged");
   end Test_Exception_Information_Text_Keeps_Well_Formed;

   procedure Test_Exception_Information_Text_Replaces_Ill_Formed (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_With_Message
        (Occurrence,
         "Raw " & Character'Val (16#FF#) & " byte, lone lead " & Character'Val (16#C2#) & ", kept " & Degree_Sign);

      T.Assert
        (Raises_On_Conversion (Ada.Exceptions.Exception_Information (Occurrence)),
         "The information is ill-formed UTF-8");

      declare
         Text : constant String := Conversions.To_UTF_8_String (Exception_Information_Text (Occurrence));
      begin
         T.Assert
           (Ada.Strings.Fixed.Index
              (Text, "Raw " & Replacement & " byte, lone lead " & Replacement & ", kept " & Degree_Sign)
            > 0,
            "Each ill-formed sequence is replaced and the rest is kept: " & Text);
      end;
   end Test_Exception_Information_Text_Replaces_Ill_Formed;

   procedure Test_Exception_Information_Text_Truncated_Character (T : in out Trendy_Test.Operation'Class) is
      use Ada.Strings.Fixed;
   begin
      T.Register;

      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_With_Message (Occurrence, "a" & 150 * Degree_Sign);

      T.Assert
        (Ada.Exceptions.Exception_Message (Occurrence) = "a" & 99 * Degree_Sign & Character'Val (16#C2#),
         "The runtime cuts the 301-byte message to 200 bytes, inside a character");
      T.Assert
        (Raises_On_Conversion (Ada.Exceptions.Exception_Information (Occurrence)),
         "The information is ill-formed UTF-8");

      declare
         Text : constant String := Conversions.To_UTF_8_String (Exception_Information_Text (Occurrence));
      begin
         T.Assert
           (Index (Text, "a" & 99 * Degree_Sign & Replacement & ASCII.LF) > 0,
            "The cut character is replaced: " & Text);
      end;
   end Test_Exception_Information_Text_Truncated_Character;

   procedure Test_Get_Blocks_Until_Set (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;
      Result     : Ada.Exceptions.Exception_Occurrence;
      Got_Fatal  : Boolean;

      Raise_And_Save (Occurrence, Test_Exception'Identity);

      declare
         task Getter is
            entry Done (Is_Fatal : out Boolean);
         end Getter;

         task body Getter is
            Local_Result : Ada.Exceptions.Exception_Occurrence;
            Local_Fatal  : Boolean;
         begin
            Holder.Get (Local_Result, Local_Fatal);
            Ada.Exceptions.Save_Occurrence (Result, Local_Result);
            select
               accept Done (Is_Fatal : out Boolean) do
                  Is_Fatal := Local_Fatal;
               end Done;
            or
               terminate;
            end select;
         end Getter;
      begin
         delay 0.1;
         Holder.Set_Recoverable
           (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
         select
            Getter.Done (Got_Fatal);
         or
            delay 5.0;
            T.Fail ("Timed out waiting for Get");
         end select;
      end;

      T.Assert (not Got_Fatal);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Occurrence));
   end Test_Get_Blocks_Until_Set;

   procedure Test_Get_Snapshot_When_Empty (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;
      Is_Fatal   : Boolean;

      Holder.Get_Snapshot (Occurrence, Is_Fatal);

      T.Assert (not Is_Fatal);
      T.Assert (Ada.Exceptions.Is_Null_Occurrence (Occurrence));
   end Test_Get_Snapshot_When_Empty;

   procedure Test_Get_Snapshot_When_Set (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;
      Snapshot   : Ada.Exceptions.Exception_Occurrence;
      Is_Fatal   : Boolean;

      Raise_And_Save (Occurrence, Test_Exception'Identity);
      Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
      Holder.Get_Snapshot (Snapshot, Is_Fatal);

      T.Assert (Is_Fatal);
      T.Assert (not Ada.Exceptions.Is_Null_Occurrence (Snapshot));
      T.Assert (Ada.Exceptions.Exception_Name (Snapshot) = Ada.Exceptions.Exception_Name (Occurrence));
   end Test_Get_Snapshot_When_Set;

   procedure Test_Initial_State (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder : Exception_Occurrence_Holder_Type;

      T.Assert (not Holder.Is_Set);
   end Test_Initial_State;

   procedure Test_Next_Report_Counts_Discarded (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder        : Exception_Occurrence_Holder_Type;
      Occurrence    : Ada.Exceptions.Exception_Occurrence;
      Other         : Ada.Exceptions.Exception_Occurrence;
      Result        : Ada.Exceptions.Exception_Occurrence;
      Dropped_After : Natural;

      Raise_And_Save (Occurrence, Test_Exception'Identity);
      Raise_And_Save (Other, Other_Exception'Identity);

      --  Nothing takes reports here, so this also checks that reporting never waits for them to be printed. The last
      --  place is kept for a fatal report.
      for I in 1 .. Max_Pending_Reports + 3 loop
         Holder.Set_Recoverable
           (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
      end loop;

      for I in 1 .. Max_Pending_Reports - 2 loop
         Holder.Next_Report (Result, Dropped_After);
         T.Assert (Dropped_After = 0);
      end loop;

      --  A report arriving once there is room again is kept, after the count of those discarded before it.
      Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Other);

      Holder.Next_Report (Result, Dropped_After);
      T.Assert (Dropped_After = 4);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Occurrence));

      Holder.Next_Report (Result, Dropped_After);
      T.Assert (Dropped_After = 0);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Other));

      select
         Holder.Next_Report (Result, Dropped_After);
         T.Fail ("Next_Report returned a report that was never made");
      else
         null;
      end select;
   end Test_Next_Report_Counts_Discarded;

   procedure Test_Fatal_Report_Is_Kept_When_Full (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder        : Exception_Occurrence_Holder_Type;
      Recoverable   : Ada.Exceptions.Exception_Occurrence;
      Fatal         : Ada.Exceptions.Exception_Occurrence;
      Result        : Ada.Exceptions.Exception_Occurrence;
      Dropped_After : Natural;

      Raise_And_Save (Recoverable, Test_Exception'Identity);
      Raise_And_Save (Fatal, Other_Exception'Identity);

      --  Recoverable reports can not crowd out the report of the fatal exception that follows them, but once it is
      --  queued the queue is full.
      for I in 1 .. Max_Pending_Reports + 3 loop
         Holder.Set_Recoverable
           (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Recoverable);
      end loop;
      Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Fatal);
      Holder.Set_Recoverable
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Recoverable);

      for I in 1 .. Max_Pending_Reports - 2 loop
         Holder.Next_Report (Result, Dropped_After);
         T.Assert (Dropped_After = 0);
         T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Recoverable));
      end loop;

      Holder.Next_Report (Result, Dropped_After);
      T.Assert (Dropped_After = 4, "The recoverable reports beyond the kept places are counted");
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Recoverable));

      Holder.Next_Report (Result, Dropped_After);
      T.Assert (Dropped_After = 1, "A report after the fatal one is counted once the queue is full");
      T.Assert
        (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Fatal),
         "The fatal report is kept behind a full queue of recoverable ones");

      select
         Holder.Next_Report (Result, Dropped_After);
         T.Fail ("Next_Report returned a report that was never made");
      else
         null;
      end select;
   end Test_Fatal_Report_Is_Kept_When_Full;

   procedure Test_Next_Report_Returns_Every_Report (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder        : Exception_Occurrence_Holder_Type;
      First_Fatal   : Ada.Exceptions.Exception_Occurrence;
      Second_Fatal  : Ada.Exceptions.Exception_Occurrence;
      Recoverable   : Ada.Exceptions.Exception_Occurrence;
      Result        : Ada.Exceptions.Exception_Occurrence;
      Dropped_After : Natural;

      Raise_And_Save (First_Fatal, Test_Exception'Identity);
      Raise_And_Save (Second_Fatal, Other_Exception'Identity);
      Raise_And_Save (Recoverable, Program_Error'Identity);

      --  Only the first of these is stored, but all of them are reported, and resetting the holder does not lose them.
      Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, First_Fatal);
      Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Second_Fatal);
      Holder.Set_Recoverable
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Recoverable);
      Holder.Reset;

      Holder.Next_Report (Result, Dropped_After);
      T.Assert (Dropped_After = 0);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (First_Fatal));

      Holder.Next_Report (Result, Dropped_After);
      T.Assert (Dropped_After = 0);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Second_Fatal));

      Holder.Next_Report (Result, Dropped_After);
      T.Assert (Dropped_After = 0);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Recoverable));

      select
         Holder.Next_Report (Result, Dropped_After);
         T.Fail ("Next_Report returned a report that was never made");
      else
         null;
      end select;
   end Test_Next_Report_Returns_Every_Report;

   procedure Test_Reset_Clears_Non_Fatal (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_And_Save (Occurrence, Test_Exception'Identity);
      Holder.Set_Recoverable
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
      T.Assert (Holder.Is_Set);

      Holder.Reset;
      T.Assert (not Holder.Is_Set);
   end Test_Reset_Clears_Non_Fatal;

   procedure Test_Reset_Does_Not_Clear_Fatal (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_And_Save (Occurrence, Test_Exception'Identity);
      Holder.Set_Fatal (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
      T.Assert (Holder.Is_Set);

      Holder.Reset;
      T.Assert (Holder.Is_Set);
   end Test_Reset_Does_Not_Clear_Fatal;

   procedure Test_Set_Fatal_Abnormal_Cause (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_And_Save (Occurrence, Test_Exception'Identity);

      begin
         Holder.Set_Fatal (Ada.Task_Termination.Abnormal, Ada.Task_Identification.Current_Task, Occurrence);
         T.Fail ("Should have raised Assert_Failure from postcondition");
      exception
         when System.Assertions.Assert_Failure =>
            null;
      end;
   end Test_Set_Fatal_Abnormal_Cause;

   procedure Test_Set_Fatal_Does_Not_Overwrite_Fatal (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder            : Exception_Occurrence_Holder_Type;
      First_Occurrence  : Ada.Exceptions.Exception_Occurrence;
      Second_Occurrence : Ada.Exceptions.Exception_Occurrence;
      Result            : Ada.Exceptions.Exception_Occurrence;
      Is_Fatal          : Boolean;

      Raise_And_Save (First_Occurrence, Test_Exception'Identity);
      Raise_And_Save (Second_Occurrence, Other_Exception'Identity);

      Holder.Set_Fatal
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, First_Occurrence);
      Holder.Set_Fatal
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Second_Occurrence);
      Holder.Get (Result, Is_Fatal);

      T.Assert (Is_Fatal);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (First_Occurrence));
   end Test_Set_Fatal_Does_Not_Overwrite_Fatal;

   procedure Test_Set_Fatal_Normal_Cause (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_And_Save (Occurrence, Test_Exception'Identity);

      begin
         Holder.Set_Fatal (Ada.Task_Termination.Normal, Ada.Task_Identification.Current_Task, Occurrence);
         T.Fail ("Should have raised Assert_Failure from postcondition");
      exception
         when System.Assertions.Assert_Failure =>
            null;
      end;
   end Test_Set_Fatal_Normal_Cause;

   procedure Test_Set_Fatal_Overwrites_Recoverable (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder                 : Exception_Occurrence_Holder_Type;
      Recoverable_Occurrence : Ada.Exceptions.Exception_Occurrence;
      Fatal_Occurrence       : Ada.Exceptions.Exception_Occurrence;
      Result                 : Ada.Exceptions.Exception_Occurrence;
      Is_Fatal               : Boolean;

      Raise_And_Save (Recoverable_Occurrence, Test_Exception'Identity);
      Raise_And_Save (Fatal_Occurrence, Other_Exception'Identity);

      Holder.Set_Recoverable
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Recoverable_Occurrence);
      Holder.Set_Fatal
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Fatal_Occurrence);
      Holder.Get (Result, Is_Fatal);

      T.Assert (Is_Fatal);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Fatal_Occurrence));
   end Test_Set_Fatal_Overwrites_Recoverable;

   procedure Test_Set_Recoverable_Abnormal_Cause (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_And_Save (Occurrence, Test_Exception'Identity);

      begin
         Holder.Set_Recoverable (Ada.Task_Termination.Abnormal, Ada.Task_Identification.Current_Task, Occurrence);
         T.Fail ("Should have raised Assert_Failure from postcondition");
      exception
         when System.Assertions.Assert_Failure =>
            null;
      end;
   end Test_Set_Recoverable_Abnormal_Cause;

   procedure Test_Set_Recoverable_Does_Not_Overwrite (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder            : Exception_Occurrence_Holder_Type;
      First_Occurrence  : Ada.Exceptions.Exception_Occurrence;
      Second_Occurrence : Ada.Exceptions.Exception_Occurrence;
      Result            : Ada.Exceptions.Exception_Occurrence;
      Is_Fatal          : Boolean;

      Raise_And_Save (First_Occurrence, Test_Exception'Identity);
      Raise_And_Save (Second_Occurrence, Other_Exception'Identity);

      Holder.Set_Recoverable
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, First_Occurrence);
      Holder.Set_Recoverable
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Second_Occurrence);
      Holder.Get (Result, Is_Fatal);

      T.Assert (not Is_Fatal);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (First_Occurrence));
   end Test_Set_Recoverable_Does_Not_Overwrite;

   procedure Test_Set_Recoverable_Normal_Cause (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;

      Raise_And_Save (Occurrence, Test_Exception'Identity);

      begin
         Holder.Set_Recoverable (Ada.Task_Termination.Normal, Ada.Task_Identification.Current_Task, Occurrence);
         T.Fail ("Should have raised Assert_Failure from postcondition");
      exception
         when System.Assertions.Assert_Failure =>
            null;
      end;
   end Test_Set_Recoverable_Normal_Cause;

   procedure Test_Set_Recoverable_Sets (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Holder     : Exception_Occurrence_Holder_Type;
      Occurrence : Ada.Exceptions.Exception_Occurrence;
      Result     : Ada.Exceptions.Exception_Occurrence;
      Is_Fatal   : Boolean;

      Raise_And_Save (Occurrence, Test_Exception'Identity);
      Holder.Set_Recoverable
        (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);

      T.Assert (Holder.Is_Set);
      Holder.Get (Result, Is_Fatal);
      T.Assert (not Is_Fatal);
      T.Assert (Ada.Exceptions.Exception_Name (Result) = Ada.Exceptions.Exception_Name (Occurrence));
   end Test_Set_Recoverable_Sets;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Enter_When_Fatal_Set'Access,
         Test_Exception_Information_Text_Keeps_Well_Formed'Access,
         Test_Exception_Information_Text_Replaces_Ill_Formed'Access,
         Test_Exception_Information_Text_Truncated_Character'Access,
         Test_Get_Blocks_Until_Set'Access,
         Test_Get_Snapshot_When_Empty'Access,
         Test_Get_Snapshot_When_Set'Access,
         Test_Initial_State'Access,
         Test_Next_Report_Counts_Discarded'Access,
         Test_Fatal_Report_Is_Kept_When_Full'Access,
         Test_Next_Report_Returns_Every_Report'Access,
         Test_Reset_Clears_Non_Fatal'Access,
         Test_Reset_Does_Not_Clear_Fatal'Access,
         Test_Set_Fatal_Abnormal_Cause'Access,
         Test_Set_Fatal_Does_Not_Overwrite_Fatal'Access,
         Test_Set_Fatal_Normal_Cause'Access,
         Test_Set_Fatal_Overwrites_Recoverable'Access,
         Test_Set_Recoverable_Abnormal_Cause'Access,
         Test_Set_Recoverable_Does_Not_Overwrite'Access,
         Test_Set_Recoverable_Normal_Cause'Access,
         Test_Set_Recoverable_Sets'Access,
         Test_UTF_8_Text'Access];
   end All_Tests;

end Prunt.Exception_Occurrence_Holders.Test;
