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

pragma Extensions_Allowed (On);

with Ada.Directories;

package Prunt.Mockable.Directories is

   function Exists (Name : String) return Boolean renames Ada.Directories.Exists;
   --  Return True when the host filesystem contains an entry named Name.

   procedure Delete_File (Name : String) renames Ada.Directories.Delete_File;
   --  Delete the named file from the host filesystem.

   procedure Rename (Old_Name, New_Name : String) renames Ada.Directories.Rename;
   --  Rename a host file from Old_Name to New_Name.

   function Size (Name : String) return Long_Long_Integer
   is (Long_Long_Integer (Ada.Directories.Size (Name)));
   --  Return the size of the named file in bytes.

end Prunt.Mockable.Directories;
