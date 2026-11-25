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

with Ada.Text_IO.C_Streams;
with Ada.Text_IO.Text_Streams;
with Interfaces.C_Streams;

package body Prunt.UTF_8_Text_IO is

   --  A line and its terminator are separate writes, so each line is written while holding the lock of File's C
   --  stream. That lock is the one which every C stdio call on the stream takes, so lines written by different tasks,
   --  such as the logger and the exception reporter on the standard output, are not mixed, and a call only ever waits
   --  for writes to the same file: a full pipe on the standard error must not hold up the standard output. The lock is
   --  recursive, so the writes made while holding it can take it again.

   procedure Lock_File (Stream : Interfaces.C_Streams.FILEs)
   with Import, Convention => C, External_Name => "flockfile";

   procedure Unlock_File (Stream : Interfaces.C_Streams.FILEs)
   with Import, Convention => C, External_Name => "funlockfile";

   procedure Put_Line (File : Ada.Text_IO.File_Type; Item : String) is
      Stream : constant Interfaces.C_Streams.FILEs := Ada.Text_IO.C_Streams.C_Stream (File);
   begin
      Lock_File (Stream);
      begin
         --  Text_IO stream writes are not subject to the encoding method. The terminator is written by New_Line rather
         --  than as part of the stream write so that File's line count stays correct: on closing a file which it
         --  believes is still on its first line, Text_IO adds a terminator of its own.
         String'Write (Ada.Text_IO.Text_Streams.Stream (File), Item);
         Ada.Text_IO.New_Line (File);
      exception
         when others =>
            Unlock_File (Stream);
            raise;
      end;
      Unlock_File (Stream);
   end Put_Line;

   procedure Put_Line (Item : String) is
   begin
      Put_Line (Ada.Text_IO.Current_Output, Item);
   end Put_Line;

   procedure Ignore_Broken_Pipe_Signal
   with Import, Convention => C, External_Name => "prunt_ignore_broken_pipe_signal";
   --  Ignore SIGPIPE if it has its default action. Defined in prunt_utf_8_text_io.c.

begin
   Ignore_Broken_Pipe_Signal;
end Prunt.UTF_8_Text_IO;
