--  Part of the Prunt Motion Controller
--
--  Copyright (C) 2026 Liam Powell (liam@prunt3d.com)
--
--  dimension_check implements the dimensionality checking of GNAT and is derived from it, in particular from
--  gcc/ada/sem_dim.adb, Copyright (C) 2011-2025, Free Software Foundation, Inc.
--
--  This program is free software: you can redistribute it and/or modify it under the terms of the GNU General Public
--  License as published by the Free Software Foundation, either version 3 of the License, or (at your option) any
--  later version.
--
--  This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
--  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
--  details.
--
--  You should have received a copy of the GNU General Public License along with this program, in the file COPYING. If
--  not, see <https://www.gnu.org/licenses/>.
--------------------------------------------------

with Ada.Calendar;
with Ada.Containers;
with Ada.Directories;
with Ada.Exceptions;        use Ada.Exceptions;
with Ada.Streams;           use Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;     use Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO;           use Ada.Text_IO;
with GNAT.OS_Lib;
with GNAT.SHA256;

package body Dimension_Check.Cache is

   use type Ada.Containers.Count_Type;

   Format : constant String := "dimension_check cache 2";
   --  The first line of a cache file. Change it when the format or the meaning of a result changes.

   Tab : constant Character := ASCII.HT;

   Format_Error : exception;

   package Hash_Maps is new
     Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => String,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   Hashes : Hash_Maps.Map;
   --  The hashes computed so far in this run, by file name. Only the environment task uses it.

   Analysing      : Boolean := False;
   Analysis_Start : Ada.Calendar.Time;
   --  Whether Start_Analysis was called, and when.

   Hashed_Late : Hash_Maps.Map;
   --  The files whose hashes were first computed after Start_Analysis, as keys.

   Timestamp_Resolution : constant Duration := 2.0;
   --  The coarsest resolution of file modification times there is reason to expect, that of FAT.

   package Path_Sorting is new Path_Vectors.Generic_Sorting;

   ---------------
   -- File_Hash --
   ---------------

   function File_Hash (Name : String) return String is
      File   : Stream_IO.File_Type;
      Buffer : Stream_Element_Array (1 .. 65_536);
      Last   : Stream_Element_Offset;
      State  : GNAT.SHA256.Context := GNAT.SHA256.Initial_Context;
   begin
      if not Hashes.Contains (Name) then
         begin
            Stream_IO.Open (File, Stream_IO.In_File, Name);
            loop
               Stream_IO.Read (File, Buffer, Last);
               exit when Last < Buffer'First;
               GNAT.SHA256.Update (State, Buffer (Buffer'First .. Last));
            end loop;
            Stream_IO.Close (File);
            Hashes.Insert (Name, GNAT.SHA256.Digest (State));
            if Analysing then
               Hashed_Late.Insert (Name, "");
            end if;
         exception
            when others =>
               if Stream_IO.Is_Open (File) then
                  Stream_IO.Close (File);
               end if;
               Hashes.Insert (Name, "");
         end;
      end if;

      return Hashes (Name);
   end File_Hash;

   -----------------------
   -- Remember_Contents --
   -----------------------

   procedure Remember_Contents (Name : String) is
      Hash : constant String := File_Hash (Name) with Unreferenced;
   begin
      null;
   end Remember_Contents;

   --------------------
   -- Start_Analysis --
   --------------------

   procedure Start_Analysis is
   begin
      Analysing := True;
      Analysis_Start := Ada.Calendar.Clock;
   end Start_Analysis;

   ---------------
   -- Text_Hash --
   ---------------

   function Text_Hash (Text : String) return String
   is (GNAT.SHA256.Digest (Text));

   ------------
   -- Escape --
   ------------

   function Escape (Text : String) return String is
      Result : Unbounded_String;
   begin
      for C of Text loop
         case C is
            when '\' =>
               Append (Result, "\\");

            when ASCII.HT =>
               Append (Result, "\t");

            when ASCII.LF =>
               Append (Result, "\n");

            when ASCII.CR =>
               Append (Result, "\r");

            when others =>
               Append (Result, C);
         end case;
      end loop;
      return To_String (Result);
   end Escape;

   --------------
   -- Unescape --
   --------------

   function Unescape (Text : String) return String is
      Result : Unbounded_String;
      I      : Natural := Text'First;
   begin
      while I <= Text'Last loop
         if Text (I) = '\' then
            if I = Text'Last then
               raise Format_Error with "unterminated escape";
            end if;

            case Text (I + 1) is
               when '\' =>
                  Append (Result, '\');

               when 't' =>
                  Append (Result, ASCII.HT);

               when 'n' =>
                  Append (Result, ASCII.LF);

               when 'r' =>
                  Append (Result, ASCII.CR);

               when others =>
                  raise Format_Error with "unknown escape";
            end case;
            I := I + 2;
         else
            Append (Result, Text (I));
            I := I + 1;
         end if;
      end loop;
      return To_String (Result);
   end Unescape;

   -----------
   -- Split --
   -----------

   function Split (Line : String; Separator : Character) return Path_Vectors.Vector is
      Result : Path_Vectors.Vector;
      Start  : Positive := Line'First;
   begin
      for I in Line'Range loop
         if Line (I) = Separator then
            Result.Append (Line (Start .. I - 1));
            Start := I + 1;
         end if;
      end loop;
      Result.Append (Line (Start .. Line'Last));
      return Result;
   end Split;

   ----------
   -- Load --
   ----------

   function Load (Name, Key : String) return Result_Maps.Map is
      File     : File_Type;
      Paths    : Path_Vectors.Vector;
      Recorded : Path_Vectors.Vector;
      Results  : Result_Maps.Map;

      Unit_Name : Unbounded_String;
      Unit      : Unit_Result;
      In_Unit   : Boolean := False;
      Valid     : Boolean := False;
      Ended     : Boolean := False;
      --  Whether the line that ends the file was read. A file without it was cut short, and its last unit may lack
      --  findings or dependencies.

      function Path_Of (Id : String) return Positive;
      --  Return the index in Paths of file number Id.

      function Unchanged (Id : Positive) return Boolean
      is (Recorded (Id) /= "" and then File_Hash (Paths (Id)) = Recorded (Id));

      procedure Finish_Unit;
      --  Keep the unit read so far if it is still valid.

      function Path_Of (Id : String) return Positive is
         Number : constant Integer := Integer'Value (Id);
      begin
         if Number not in 1 .. Integer (Paths.Length) then
            raise Format_Error with "unknown file number";
         end if;
         return Number;
      end Path_Of;

      procedure Finish_Unit is
      begin
         if In_Unit and then Valid then
            Results.Include (To_String (Unit_Name), Unit);
         end if;
         In_Unit := False;
      end Finish_Unit;

   begin
      if not Ada.Directories.Exists (Name) then
         return Results;
      end if;

      Open (File, In_File, Name);

      if End_Of_File (File) or else Get_Line (File) /= Format then
         Close (File);
         return Results;
      end if;

      if End_Of_File (File) or else Get_Line (File) /= "key" & Tab & Key then
         Close (File);
         return Results;
      end if;

      while not End_Of_File (File) loop
         declare
            Fields : constant Path_Vectors.Vector := Split (Get_Line (File), Tab);
            Kind   : constant String := Fields.First_Element;
         begin
            if Ended then
               raise Format_Error with "a line after the end";

            elsif Kind = "end" and then Fields.Length = 1 then
               Ended := True;

            elsif Kind = "file" and then Fields.Length = 4 then
               if Integer'Value (Fields (2)) /= Integer (Paths.Length) + 1 then
                  raise Format_Error with "file numbers out of order";
               end if;
               Recorded.Append (Fields (3));
               Paths.Append (Unescape (Fields (4)));

            elsif Kind = "unit" and then Fields.Length = 2 then
               Finish_Unit;
               declare
                  Id : constant Positive := Path_Of (Fields (2));
               begin
                  Unit_Name := To_Unbounded_String (Paths (Id));
                  Unit := (others => <>);
                  In_Unit := True;
                  Valid := Unchanged (Id);
               end;

            elsif Kind = "deps" and then Fields.Length = 2 and then In_Unit then
               if Fields (2) /= "" then
                  for Id_Image of Split (Fields (2), ' ') loop
                     declare
                        Id : constant Positive := Path_Of (Id_Image);
                     begin
                        Unit.Dependencies.Append (Paths (Id));
                        Valid := Valid and then Unchanged (Id);
                     end;
                  end loop;
               end if;

            elsif Kind = "finding" and then Fields.Length = 6 and then In_Unit then
               declare
                  File_Name : constant String := Unescape (Fields (5));
                  Message   : constant String := Unescape (Fields (6));
               begin
                  Unit.Findings.Append
                    (Reports.Finding'
                       (File_Length    => File_Name'Length,
                        Message_Length => Message'Length,
                        Kind           => Reports.Severity'Value (Fields (2)),
                        Line           => Positive'Value (Fields (3)),
                        Column         => Positive'Value (Fields (4)),
                        File           => File_Name,
                        Message        => Message));
               end;

            else
               raise Format_Error with "unexpected line";
            end if;
         end;
      end loop;

      if not Ended then
         raise Format_Error with "the file is incomplete";
      end if;

      Finish_Unit;
      Close (File);
      return Results;

   exception
      when E : others =>
         if Is_Open (File) then
            Close (File);
         end if;
         Put_Line
           (Standard_Error,
            "dimension_check: ignoring the unreadable cache " & Name & " (" & Exception_Message (E) & ")");
         return Result_Maps.Empty_Map;
   end Load;

   ----------
   -- Save --
   ----------

   procedure Save (Name, Key : String; Results : Result_Maps.Map) is
      Process   : constant Integer := GNAT.OS_Lib.Pid_To_Integer (GNAT.OS_Lib.Current_Process_Id);
      Temporary : constant String := Name & ".tmp-" & Trim (Process'Image, Ada.Strings.Both);
      --  Named for this process, so that another run saving the same cache at the same time writes another file.
      File      : File_Type;
      Created   : Boolean := False;
      Ids       : Hash_Maps.Map;
      Units     : Path_Vectors.Vector;
      Success   : Boolean;

      procedure Discard_Temporary;
      --  Close and delete the temporary file if this run created it. A failure to is ignored: the cache is optional.

      function Readable (Unit_Name : String) return Boolean;
      --  Return whether the unit and every file it depends on can be read, and have the contents that were analysed.

      function Hashed_As_Analysed (Path : String) return Boolean;
      --  Return whether the hash of file Path is of the contents that were analysed: it was computed before the
      --  analysis, or the file was last modified before it started.

      function Hashed_As_Analysed (Path : String) return Boolean is
         use type Ada.Calendar.Time;
      begin
         return
           File_Hash (Path) /= ""
           and then
             (not Hashed_Late.Contains (Path)
              or else Ada.Directories.Modification_Time (Path) < Analysis_Start - Timestamp_Resolution);
      exception
         when others =>
            return False;
      end Hashed_As_Analysed;

      procedure Number (Path : String);
      --  Write a "file" line for Path unless it already has a number.

      procedure Discard_Temporary is
      begin
         if Is_Open (File) then
            Close (File);
         end if;
         if Created then
            Ada.Directories.Delete_File (Temporary);
         end if;
      exception
         when others =>
            null;
      end Discard_Temporary;

      function Readable (Unit_Name : String) return Boolean is
      begin
         if not Hashed_As_Analysed (Unit_Name) then
            return False;
         end if;
         for Dependency of Results (Unit_Name).Dependencies loop
            if not Hashed_As_Analysed (Dependency) then
               return False;
            end if;
         end loop;
         return True;
      end Readable;

      procedure Number (Path : String) is
      begin
         if not Ids.Contains (Path) then
            declare
               Id : constant String := Trim (Natural'Image (Natural (Ids.Length) + 1), Ada.Strings.Both);
            begin
               Ids.Insert (Path, Id);
               Put_Line (File, "file" & Tab & Id & Tab & File_Hash (Path) & Tab & Escape (Path));
            end;
         end if;
      end Number;

   begin
      for C in Results.Iterate loop
         if Readable (Result_Maps.Key (C)) then
            Units.Append (Result_Maps.Key (C));
         end if;
      end loop;
      Path_Sorting.Sort (Units);

      Create (File, Out_File, Temporary);
      Created := True;
      Put_Line (File, Format);
      Put_Line (File, "key" & Tab & Key);

      for Unit_Name of Units loop
         Number (Unit_Name);
         for Dependency of Results (Unit_Name).Dependencies loop
            Number (Dependency);
         end loop;
      end loop;

      for Unit_Name of Units loop
         declare
            Result : constant Unit_Result := Results (Unit_Name);
            Deps   : Unbounded_String;
         begin
            Put_Line (File, "unit" & Tab & Ids (Unit_Name));
            for Dependency of Result.Dependencies loop
               if Length (Deps) > 0 then
                  Append (Deps, ' ');
               end if;
               Append (Deps, Ids (Dependency));
            end loop;
            Put_Line (File, "deps" & Tab & To_String (Deps));
            for Item of Result.Findings loop
               Put_Line
                 (File,
                  "finding"
                  & Tab
                  & Reports.Severity'Image (Item.Kind)
                  & Tab
                  & Trim (Item.Line'Image, Ada.Strings.Both)
                  & Tab
                  & Trim (Item.Column'Image, Ada.Strings.Both)
                  & Tab
                  & Escape (Item.File)
                  & Tab
                  & Escape (Item.Message));
            end loop;
         end;
      end loop;

      Put_Line (File, "end");
      Close (File);
      GNAT.OS_Lib.Rename_File (Temporary, Name, Success);
      if not Success then
         Discard_Temporary;
         Put_Line (Standard_Error, "dimension_check: cannot replace the cache " & Name);
      end if;

   exception
      when E : others =>
         Discard_Temporary;
         Put_Line
           (Standard_Error, "dimension_check: cannot save the cache " & Name & " (" & Exception_Message (E) & ")");
   end Save;

end Dimension_Check.Cache;
