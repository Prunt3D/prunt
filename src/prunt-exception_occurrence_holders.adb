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

with Ada.Exceptions.Is_Null_Occurrence;
with Ada.Streams;
with Ada.Text_IO;
with Prunt.UTF_8_Text_IO;
with VSS.Strings.Converters.Decoders;

package body Prunt.Exception_Occurrence_Holders is

   protected body Exception_Occurrence_Holder_Type is
      procedure Set_Fatal
        (Cause      : Ada.Task_Termination.Cause_Of_Termination;
         ID         : Ada.Task_Identification.Task_Id;
         Occurrence : Ada.Exceptions.Exception_Occurrence)
      is
         use type Ada.Task_Termination.Cause_Of_Termination;

         pragma Unreferenced (ID);
      begin
         if Cause = Ada.Task_Termination.Normal then
            return;
         end if;

         if Cause = Ada.Task_Termination.Abnormal then
            --  TODO: This indicates that a task was aborted. What is the correct action here?
            return;
         end if;

         if Ada.Exceptions.Is_Null_Occurrence (Data) or else not Fatal_Occurrence_Stored then
            Ada.Exceptions.Save_Occurrence (Data, Occurrence);
            Fatal_Occurrence_Stored := True;
         end if;

         Queue_Report (Occurrence);
      end Set_Fatal;

      procedure Set_Recoverable
        (Cause      : Ada.Task_Termination.Cause_Of_Termination;
         ID         : Ada.Task_Identification.Task_Id;
         Occurrence : Ada.Exceptions.Exception_Occurrence)
      is
         use type Ada.Task_Termination.Cause_Of_Termination;

         pragma Unreferenced (ID);
      begin
         if Cause = Ada.Task_Termination.Normal then
            return;
         end if;

         if Cause = Ada.Task_Termination.Abnormal then
            --  TODO: This indicates that a task was aborted. What is the correct action here?
            return;
         end if;

         if Ada.Exceptions.Is_Null_Occurrence (Data) then
            Ada.Exceptions.Save_Occurrence (Data, Occurrence);
         end if;

         Queue_Report (Occurrence);
      end Set_Recoverable;

      entry Get (Occurrence : out Ada.Exceptions.Exception_Occurrence; Is_Fatal : out Boolean)
        when not Ada.Exceptions.Is_Null_Occurrence (Data)
      is
      begin
         Is_Fatal := Fatal_Occurrence_Stored;
         Ada.Exceptions.Save_Occurrence (Occurrence, Data);
      end Get;

      procedure Get_Snapshot (Occurrence : out Ada.Exceptions.Exception_Occurrence; Is_Fatal : out Boolean) is
      begin
         Is_Fatal := Fatal_Occurrence_Stored;
         Ada.Exceptions.Save_Occurrence (Occurrence, Data);
      end Get_Snapshot;

      entry Enter_When_Fatal_Set when Fatal_Occurrence_Stored is
      begin
         null;
      end Enter_When_Fatal_Set;

      function Is_Set return Boolean
      is (not Ada.Exceptions.Is_Null_Occurrence (Data));

      procedure Reset is
      begin
         if not Fatal_Occurrence_Stored then
            Ada.Exceptions.Save_Occurrence (Data, Ada.Exceptions.Null_Occurrence);
         end if;
      end Reset;

      entry Next_Report (Occurrence : out Ada.Exceptions.Exception_Occurrence; Dropped_After : out Natural)
        when Pending_Count > 0
      is
      begin
         Ada.Exceptions.Save_Occurrence (Occurrence, Pending (Pending_First).Occurrence);
         Dropped_After := Pending (Pending_First).Dropped_After;
         Pending (Pending_First).Dropped_After := 0;
         Pending_First := Pending_First + 1;
         Pending_Count := Pending_Count - 1;
      end Next_Report;

      procedure Queue_Report (Occurrence : Ada.Exceptions.Exception_Occurrence) is
         Places : constant Natural :=
           (if Fatal_Occurrence_Stored then Max_Pending_Reports else Max_Pending_Reports - 1);
         --  Set_Fatal stores its first occurrence before queueing it, so that report may take the last place.
      begin
         if Pending_Count >= Places then
            declare
               Last : Pending_Report renames Pending (Pending_First + Pending_Report_Index (Pending_Count - 1));
            begin
               if Last.Dropped_After < Natural'Last then
                  Last.Dropped_After := Last.Dropped_After + 1;
               end if;
            end;
         else
            Ada.Exceptions.Save_Occurrence
              (Pending (Pending_First + Pending_Report_Index (Pending_Count)).Occurrence, Occurrence);
            Pending_Count := Pending_Count + 1;
         end if;
      end Queue_Report;

      function Null_Occurrence return Ada.Exceptions.Exception_Occurrence is
      begin
         return X : Ada.Exceptions.Exception_Occurrence do
            Ada.Exceptions.Save_Occurrence (X, Ada.Exceptions.Null_Occurrence);
         end return;
      end Null_Occurrence;
   end Exception_Occurrence_Holder_Type;

   function Exception_Information_Text (Occurrence : Ada.Exceptions.Exception_Occurrence) return Virtual_String is
      Information : constant String := Ada.Exceptions.Exception_Information (Occurrence);
      Bytes       : Ada.Streams.Stream_Element_Array (1 .. Information'Length);
      Decoder     : VSS.Strings.Converters.Decoders.Virtual_String_Decoder;
   begin
      for I in Information'Range loop
         Bytes (Ada.Streams.Stream_Element_Offset (I - Information'First + 1)) := Character'Pos (Information (I));
      end loop;

      Decoder.Initialize ("UTF-8");
      --  Without Stop_On_Error the decoder replaces each ill-formed sequence and goes on. End_Of_Data defaults to
      --  True, so an incomplete sequence at the end is replaced as well.
      return Decoder.Decode (Bytes);
   end Exception_Information_Text;

   task body Report_Printer is
      Occurrence    : Ada.Exceptions.Exception_Occurrence;
      Dropped_After : Natural;
   begin
      loop
         Holder.Next_Report (Occurrence, Dropped_After);
         begin
            UTF_8_Text_IO.Put_Line (Ada.Exceptions.Exception_Information (Occurrence));
            if Dropped_After > 0 then
               UTF_8_Text_IO.Put_Line
                 ("Discarded" & Dropped_After'Image & " later exception reports while earlier ones waited to print.");
            end if;
            Ada.Text_IO.Flush;
         exception
            when others =>
               --  The output is unusable, so there is nowhere to report this. Letting it propagate would end this
               --  task, and the fallback termination handler would turn an output failure into a fatal error.
               null;
         end;
      end loop;
   end Report_Printer;

end Prunt.Exception_Occurrence_Holders;
