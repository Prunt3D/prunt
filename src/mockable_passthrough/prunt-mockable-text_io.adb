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

with Ada.Strings.Fixed;
with Ada.Text_IO.C_Streams;
with GNAT.OS_Lib;
with Interfaces.C_Streams;

package body Prunt.Mockable.Text_IO is

   function Descriptor (File : File_Type) return Interfaces.C_Streams.int
   is (Interfaces.C_Streams.fileno (Ada.Text_IO.C_Streams.C_Stream (File)));
   --  Return the file descriptor of an open file.

   procedure Open_Again (File : in out File_Type; Source : File_Type; Form : String := "") is
   begin
      Ada.Text_IO.Open
        (File,
         Ada.Text_IO.In_File,
         "/proc/self/fd/" & Ada.Strings.Fixed.Trim (Descriptor (Source)'Image, Ada.Strings.Both),
         Form);
   end Open_Again;

   function Size (File : File_Type) return Long_Long_Integer
   is (Long_Long_Integer (GNAT.OS_Lib.File_Length64 (GNAT.OS_Lib.File_Descriptor (Descriptor (File)))));

end Prunt.Mockable.Text_IO;
