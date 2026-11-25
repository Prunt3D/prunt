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

with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Vectors;
with Ada.Strings.Hash;
with Dimension_Check.Reports;

package Dimension_Check.Cache is

   --  The results of earlier checks, kept in a file so that a source is checked again only when it or a unit it
   --  depends on has changed. A result is reused while the checked file and every file of the units it depends on
   --  (Libadalang's Unit_Dependencies: the units it withs, its parent, its spec, and theirs in turn) have the
   --  contents they had when it was saved, and the run has the same key (the tool, its options and the project
   --  files). Checking a unit does not depend on other units' bodies or on the units checked before it, so this is
   --  enough. See "Incremental checking" in the README.

   package Path_Vectors is new Ada.Containers.Indefinite_Vectors (Positive, String);

   type Unit_Result is record
      Dependencies : Path_Vectors.Vector;
      --  The files of the units that the checked unit depends on. The checked file itself is not included.

      Findings : Reports.Finding_Vectors.Vector;
      --  The findings of checking the unit, wherever they are located.
   end record;

   package Result_Maps is new
     Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Unit_Result,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");
   --  Results by the full name of the checked file.

   function File_Hash (Name : String) return String;
   --  Return the SHA-256 of the contents of file Name in hexadecimal, or "" if it cannot be read. The hash of a file
   --  is computed once per run and then remembered. Only the environment task may call it.

   procedure Remember_Contents (Name : String);
   --  Compute the hash of file Name now, as File_Hash does. Call it for each file before checking it, so that its
   --  result is saved against the contents that were checked even if the file changes during the run.

   procedure Start_Analysis;
   --  Record that the sources are about to be analysed. The hash of a file first computed after that, as for a
   --  dependency that no earlier result mentions, may be of contents other than those analysed, so Save keeps a
   --  result that depends on such a file only if the file was last modified before then.

   function Text_Hash (Text : String) return String;
   --  Return the SHA-256 of Text in hexadecimal.

   function Load (Name, Key : String) return Result_Maps.Map;
   --  Return the results saved in file Name whose checked file and dependencies are unchanged. Return none if the
   --  file does not exist, was saved with another Key, or cannot be read, which is reported on standard error.

   procedure Save (Name, Key : String; Results : Result_Maps.Map);
   --  Replace file Name with Results, recorded against Key and the contents of the files they mention. A result
   --  that mentions a file that cannot be read, or that may have changed while it was analysed, is left out. A
   --  failure to write the file is reported on standard error and otherwise ignored, as the next run then just checks
   --  more sources.

end Dimension_Check.Cache;
