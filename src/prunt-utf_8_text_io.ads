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

with Ada.Text_IO;

package Prunt.UTF_8_Text_IO is

   --  Ada.Text_IO.Put_Line treats a String as Latin-1. When the file's wide character encoding method is not brackets,
   --  it encodes each upper-half character with that method. Executables bound with -gnatW8 use UTF-8 for the
   --  standard files, so a String of UTF-8 bytes, such as the result of To_UTF_8_String, would be encoded a second
   --  time: the degree sign, C2 B0, would be written as C3 82 C2 B0 and displayed as "Â°".

   procedure Put_Line (File : Ada.Text_IO.File_Type; Item : String);
   --  Write Item, which holds UTF-8 bytes, and a line terminator to File without changing the bytes, whatever File's
   --  wide character encoding method is. Lines written by concurrent calls are not mixed, but a line can still be
   --  mixed with output written to File by other means.

   procedure Put_Line (Item : String);
   --  Put_Line to the current default output file.

end Prunt.UTF_8_Text_IO;
