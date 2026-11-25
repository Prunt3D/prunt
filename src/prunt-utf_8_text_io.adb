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

with Ada.Text_IO.Text_Streams;

package body Prunt.UTF_8_Text_IO is

   protected Output_Lock is
      --  Held while a line and its terminator are written, which are separate writes, so that lines written by
      --  different tasks, such as the logger and the exception reporter on the standard output, are not mixed. A
      --  protected action can not do the writing itself, as Text_IO operations are potentially blocking.

      entry Seize;
      procedure Release;
   private
      Seized : Boolean := False;
   end Output_Lock;

   protected body Output_Lock is
      entry Seize when not Seized is
      begin
         Seized := True;
      end Seize;

      procedure Release is
      begin
         Seized := False;
      end Release;
   end Output_Lock;

   procedure Put_Line (File : Ada.Text_IO.File_Type; Item : String) is
   begin
      Output_Lock.Seize;
      begin
         --  Text_IO stream writes are not subject to the encoding method. The terminator is written by New_Line rather
         --  than as part of the stream write so that File's line count stays correct: on closing a file which it
         --  believes is still on its first line, Text_IO adds a terminator of its own.
         String'Write (Ada.Text_IO.Text_Streams.Stream (File), Item);
         Ada.Text_IO.New_Line (File);
      exception
         when others =>
            Output_Lock.Release;
            raise;
      end;
      Output_Lock.Release;
   end Put_Line;

   procedure Put_Line (Item : String) is
   begin
      Put_Line (Ada.Text_IO.Current_Output, Item);
   end Put_Line;

end Prunt.UTF_8_Text_IO;
