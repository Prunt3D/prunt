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
with Ada.Task_Identification;
with Ada.Task_Termination;

package Prunt.Exception_Occurrence_Holders is

   Max_Pending_Reports : constant := 16;
   --  Number of exception reports a holder keeps for its Report_Printer. Reports arriving while the buffer is full
   --  are counted and announced instead of being kept. Until a fatal exception has been stored, the last place is
   --  kept for it, so that recoverable reports can not crowd out the report of what stopped the controller.

   type Pending_Report_Index is mod Max_Pending_Reports;

   type Pending_Report is limited record
      Occurrence    : Ada.Exceptions.Exception_Occurrence;
      Dropped_After : Natural := 0;
      --  Number of reports discarded after this one because the buffer was full.
   end record;

   type Pending_Report_Array is array (Pending_Report_Index) of Pending_Report;

   protected type Exception_Occurrence_Holder_Type is
      function Is_Set return Boolean;
      --  Check if any exceptions have been stored.

      procedure Set_Fatal
        (Cause      : Ada.Task_Termination.Cause_Of_Termination;
         ID         : Ada.Task_Identification.Task_Id;
         Occurrence : Ada.Exceptions.Exception_Occurrence)
      with Post => Is_Set;
      --  Store an exception if no fatal exception has been stored previously. Every exception is also queued for
      --  Next_Report so that a Report_Printer can print it.

      procedure Set_Recoverable
        (Cause      : Ada.Task_Termination.Cause_Of_Termination;
         ID         : Ada.Task_Identification.Task_Id;
         Occurrence : Ada.Exceptions.Exception_Occurrence)
      with Post => Is_Set;
      --  Store an exception if no exception has been stored previously. Every exception is also queued for
      --  Next_Report so that a Report_Printer can print it.

      entry Get (Occurrence : out Ada.Exceptions.Exception_Occurrence; Is_Fatal : out Boolean);
      --  Get the stored exception. Blocks until an exception is available.

      procedure Get_Snapshot (Occurrence : out Ada.Exceptions.Exception_Occurrence; Is_Fatal : out Boolean);
      --  Copy the current exception state without blocking. Occurrence is null when no exception has been set.

      entry Enter_When_Fatal_Set;

      procedure Reset;

      entry Next_Report (Occurrence : out Ada.Exceptions.Exception_Occurrence; Dropped_After : out Natural);
      --  Remove the oldest exception passed to Set_Fatal or Set_Recoverable that has not been taken yet. Blocks until
      --  one is available. Dropped_After is the number of later exceptions that were discarded, without being
      --  queued, because Max_Pending_Reports were already waiting. Reset does not clear this queue.
   private
      function Null_Occurrence return Ada.Exceptions.Exception_Occurrence;
      procedure Queue_Report (Occurrence : Ada.Exceptions.Exception_Occurrence);
      --  Queue Occurrence for Next_Report, or count it as discarded if there is no place for it.
      Data                    : aliased Ada.Exceptions.Exception_Occurrence := Null_Occurrence;
      Fatal_Occurrence_Stored : Boolean := False;
      Pending                 : Pending_Report_Array;
      Pending_First           : Pending_Report_Index := 0;
      Pending_Count           : Natural range 0 .. Max_Pending_Reports := 0;
   end Exception_Occurrence_Holder_Type;

   function UTF_8_Text (Item : String) return Virtual_String;
   --  Return Item, which should hold UTF-8 bytes, with each ill-formed sequence replaced by U+FFFD, where
   --  Conversions.To_Virtual_String would raise Constraint_Error.

   function Exception_Information_Text (Occurrence : Ada.Exceptions.Exception_Occurrence) return Virtual_String;
   --  Return UTF_8_Text of the Exception_Information of Occurrence. A stored occurrence can hold ill-formed text: a
   --  hardware adapter can pass any bytes to Report_External_Error, and the runtime cuts exception messages to 200
   --  bytes, which can split a multibyte character.

   task type Report_Printer (Holder : not null access Exception_Occurrence_Holder_Type);
   --  Print the information of every exception reported to Holder on the current output and flush it. Never
   --  terminates.
   --
   --  The holder's protected operations only queue reports. Writing the output there would keep the holder locked
   --  for as long as the write blocks, which is indefinitely when standard output is a pipe nobody reads, a terminal
   --  stopped by XOFF, or a stream whose lock another blocked writer holds. Every task that waits on the holder to
   --  learn about an error, including the controller before it can start a safe shutdown, would then wait as well.

end Prunt.Exception_Occurrence_Holders;
