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

with Ada.IO_Exceptions;
with Ada.Strings.Unbounded;
with Prunt.Mockable.Directories;
with Prunt.Mockable.Text_IO.Unbounded_IO;
with VSS.Strings.Conversions;

package body Prunt.Gcode_Queues is

   use type Reader_State_Pointers.Ref;

   procedure Close_File (State : in out Reader_State) is
   begin
      if Mockable.Text_IO.Is_Open (State.File) then
         Mockable.Text_IO.Close (State.File);
      end if;
   end Close_File;

   procedure Open (Reader : in out Line_Reader; Name : Virtual_String) is
      UTF_8_Name : constant String := Conversions.To_UTF_8_String (Name);

      function New_State return Reader_State
      is (others => <>);

      State : Reader_State_Pointers.Ref;
   begin
      --  Reader only takes the state once the file is open, so a failed open leaves it closed.
      State.Set (New_State'Access);
      Mockable.Text_IO.Open (State.Get.File, Mockable.Text_IO.In_File, UTF_8_Name, Form => "shared=no");
      begin
         State.Get.Total_Size := Mockable.Directories.Size (UTF_8_Name);
      exception
         when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error | Ada.IO_Exceptions.Device_Error =>
            State.Get.Total_Size := 0;
      end;
      Reader.State := State;
   end Open;

   procedure Close (Reader : in out Line_Reader) is
   begin
      Reader.State := Reader_State_Pointers.Null_Ref;
   end Close;

   function Is_Open (Reader : Line_Reader) return Boolean
   is (not Reader.State.Is_Null);

   function End_Of_File (Reader : Line_Reader) return Boolean
   is (Mockable.Text_IO.End_Of_File (Reader.State.Get.File));

   procedure Read_Line (Reader : in out Line_Reader; Line : out Virtual_String) is
      State : constant Reader_State_Pointers.Reference_Type := Reader.State.Get;
      Text  : constant Ada.Strings.Unbounded.Unbounded_String := Mockable.Text_IO.Unbounded_IO.Get_Line (State.File);
   begin
      State.Line := @ + 1;
      State.Bytes := @ + Long_Long_Integer (Ada.Strings.Unbounded.Length (Text)) + 1;
      Line := Conversions.To_Virtual_String (Text);
   end Read_Line;

   function Line_Number (Reader : Line_Reader) return File_Line_Count
   is (if Reader.State.Is_Null then 0 else Reader.State.Get.Line);

   function Bytes_Read (Reader : Line_Reader) return Long_Long_Integer
   is (if Reader.State.Is_Null then 0 else Reader.State.Get.Bytes);

   function File_Size (Reader : Line_Reader) return Long_Long_Integer
   is (if Reader.State.Is_Null then 0 else Reader.State.Get.Total_Size);

   procedure Rewind (Reader : in out Line_Reader) is
      State : constant Reader_State_Pointers.Reference_Type := Reader.State.Get;
   begin
      Mockable.Text_IO.Reset (State.File);
      State.Line := 0;
      State.Bytes := 0;
   end Rewind;

   procedure Move (Source : in out Line_Reader; Target : in out Line_Reader) is
   begin
      --  Only a reader refers to its own state, or two closed readers to none, so this skips the case where clearing
      --  Source would close Target too.
      if Target.State /= Source.State then
         Target.State := Source.State;
         Source.State := Reader_State_Pointers.Null_Ref;
      end if;
   end Move;

   protected body Queue is
      procedure Try_Claim (Reason : Virtual_String; Succeeded : out Boolean) is
      begin
         Succeeded :=
           not Claimed
           and then not Item_In_Flight
           and then not Is_Open (Current_File)
           and then Current_Command = ""
           and then not Control_Pending
           and then not Is_Open (Pending_Estimate);
         if Succeeded then
            Claimed := True;
            Current_Claim := Reason;
         end if;
      end Try_Claim;

      procedure Release_Claim is
      begin
         Claimed := False;
         Current_Claim := "";
      end Release_Claim;

      function Claim_Reason return Virtual_String is
      begin
         return Current_Claim;
      end Claim_Reason;

      procedure Try_Set_File (File_Name : Virtual_String; Succeeded : out Boolean) is
      begin
         if Claimed or else Is_Open (Current_File) then
            Succeeded := False;
         else
            begin
               Current_File_Name := File_Name;
               Open (Current_File, File_Name);
               Succeeded := True;
            exception
               --  Expected filesystem failures are ordinary failed opens. Let unexpected exceptions propagate.
               when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error | Ada.IO_Exceptions.Device_Error =>
                  Succeeded := False;
            end;

            if Succeeded then
               Close (Estimate_Reader);
               begin
                  Open (Estimate_Reader, File_Name);
               exception
                  when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error | Ada.IO_Exceptions.Device_Error =>
                     --  The reader stays closed, so there is no estimate reader.
                     null;
               end;
            end if;
         end if;
      end Try_Set_File;

      procedure Try_Set_Estimate (File_Name : Virtual_String; Succeeded : out Boolean) is
      begin
         Succeeded := False;
         if Claimed
           or else Is_Open (Current_File)
           or else Current_Command /= ""
           or else Control_Pending
           or else Is_Open (Pending_Estimate)
         then
            return;
         end if;

         begin
            Open (Pending_Estimate, File_Name);
         exception
            when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error | Ada.IO_Exceptions.Device_Error =>
               return;
         end;
         Estimate_Name := File_Name;
         Estimate_Announced := False;
         Succeeded := True;
      end Try_Set_Estimate;

      procedure Take_Pending_Estimate (Reader : in out Line_Reader) is
      begin
         if Estimate_Announced then
            Move (Source => Pending_Estimate, Target => Reader);
            Estimate_Announced := False;
         else
            Close (Reader);
         end if;
      end Take_Pending_Estimate;

      procedure Take_Estimate_Reader (Reader : in out Line_Reader) is
      begin
         Move (Source => Started_Reader, Target => Reader);
      end Take_Estimate_Reader;

      procedure Close_Current_File is
      begin
         Close (Current_File);
         Current_File_Name := "";
         Close (Estimate_Reader);
      end Close_Current_File;

      procedure Stop_Waiting is
      begin
         Stop_Requested := True;
      end Stop_Waiting;

      procedure Reset_Stop_Request is
      begin
         Stop_Requested := False;
         Item_In_Flight := False;
      end Reset_Stop_Request;

      procedure Finish_Item is
      begin
         Item_In_Flight := False;
      end Finish_Item;

      procedure Cancel_File is
      begin
         Close_Current_File;
         Close (Started_Reader);
      end Cancel_File;

      procedure Try_Set_Command (Command : Virtual_String; Command_ID : Gcode_Command_ID; Succeeded : out Boolean) is
      begin
         if Claimed or else Is_Open (Current_File) or else Current_Command /= "" then
            Succeeded := False;
         else
            Current_Command := Command;
            Current_Command_ID := Command_ID;
            Succeeded := True;
         end if;
      end Try_Set_Command;

      procedure Cancel_Command is
      begin
         Current_Command := "";
         Current_Command_ID := 0;
      end Cancel_Command;

      procedure Try_Set_Control
        (Request    : Machine_Control.Request;
         Request_ID : Gcode_Command_ID;
         Result     : out Machine_Control.Submission_Result) is
      begin
         if Claimed then
            Result := Machine_Control.Queue_Claimed;
         elsif Control_Pending or else Current_Command /= "" then
            Result := Machine_Control.Control_Busy;
         elsif Is_Open (Current_File) then
            Result := Machine_Control.Gcode_Busy;
         else
            Pending_Control := Request;
            Pending_Control_ID := Request_ID;
            Control_Pending := True;
            Result := Machine_Control.Accepted;
         end if;
      end Try_Set_Control;

      procedure Cancel_All is
      begin
         Cancel_File;
         Cancel_Command;
         Control_Pending := False;
         Pending_Control_ID := 0;
         Close (Pending_Estimate);
         Estimate_Announced := False;
         Cancellation_Count := @ + 1;
      end Cancel_All;

      function Line_Is_Stale (Source : Queue_Item_Source) return Boolean is
      begin
         return Source.Generation /= Cancellation_Count;
      end Line_Is_Stale;

      function Get_Current_File return Virtual_String is
      begin
         return Current_File_Name;
      end Get_Current_File;

      function Get_Current_Line_Number return File_Line_Count is
      begin
         return Line_Number (Current_File);
      end Get_Current_Line_Number;

      function Get_Current_Command return Virtual_String is
      begin
         return Current_Command;
      end Get_Current_Command;

      entry Get_Next_Line
        (Line : out Virtual_String; Source : out Queue_Item_Source; End_Of_Item : out Boolean; Stopped : out Boolean)
        when Stop_Requested
          or else Is_Open (Current_File)
          or else Current_Command /= ""
          or else Control_Pending
          or else (Is_Open (Pending_Estimate) and then not Estimate_Announced)
      is
      begin
         if Stop_Requested then
            Line := "";
            Source := (Kind => Command_Item, Generation => Cancellation_Count, Command_ID => 0);
            End_Of_Item := False;
            Stopped := True;
            Stop_Requested := False;
         elsif Is_Open (Pending_Estimate) and then not Estimate_Announced then
            --  It was queued while nothing else was, so whatever is queued now came after it.
            Line := "";
            Source :=
              (Kind => Estimate_Item, Generation => Cancellation_Count, File_Name => Estimate_Name, Line_Number => 0);
            End_Of_Item := True;
            Stopped := False;
            Estimate_Announced := True;
         elsif Control_Pending then
            Line := "";
            Source :=
              (Kind        => Control_Item,
               Generation  => Cancellation_Count,
               Request_ID  => Pending_Control_ID,
               Request     => Pending_Control,
               Beside_File => Is_Open (Current_File));
            End_Of_Item := True;
            Stopped := False;
            Control_Pending := False;
            Pending_Control_ID := 0;
         elsif Is_Open (Current_File) then
            --  The file is closed once its last line is read, so it is only at its end here if it has no lines. GNAT
            --  also counts a file holding just a line terminator as having none. Such a file still ends, with an empty
            --  line 0, so that the consumer sees it start and finish.
            if End_Of_File (Current_File) then
               Line := "";
               End_Of_Item := True;
            else
               Read_Line (Current_File, Line);
               End_Of_Item := End_Of_File (Current_File);
            end if;

            Source :=
              (Kind        => File_Item,
               Generation  => Cancellation_Count,
               File_Name   => Current_File_Name,
               Line_Number => Line_Number (Current_File));
            Stopped := False;

            if Source.Line_Number <= 1 then
               --  Hand the estimate reader over with the first line, as the file may end with it and another file may
               --  be set before the consumer takes the reader.
               Move (Source => Estimate_Reader, Target => Started_Reader);
            end if;

            if End_Of_Item then
               Close_Current_File;
            end if;
         else
            Line := Current_Command;
            Source := (Kind => Command_Item, Generation => Cancellation_Count, Command_ID => Current_Command_ID);
            End_Of_Item := True;
            Stopped := False;
            Current_Command := "";
            Current_Command_ID := 0;
         end if;

         Item_In_Flight := not Stopped;
      end Get_Next_Line;
   end Queue;

end Prunt.Gcode_Queues;
