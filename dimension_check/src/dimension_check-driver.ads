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

with Ada.Containers.Indefinite_Vectors;
with Dimension_Check.Analysis; use Dimension_Check.Analysis;
with Dimension_Check.Cache;
with Libadalang.Analysis;      use Libadalang.Analysis;
with Libadalang.Project_Provider;

package Dimension_Check.Driver is

   --  The sources are checked one after another, by the calling task, in a single Libadalang analysis context.
   --  Checking them in parallel, with a context per task, is not reliable: Libadalang shares a lookup cache between
   --  analysis contexts without a lock, and its project unit provider queries a GPR2 project tree that is not safe to
   --  use from several tasks. README.md explains both.

   package Name_Vectors is new Ada.Containers.Indefinite_Vectors (Positive, String);

   procedure Check_Files
     (Files          : Libadalang.Project_Provider.Filename_Vectors.Vector;
      Unit_Provider  : Unit_Provider_Reference;
      Charset        : String;
      Extras         : Extra_Check_Set;
      Keep_Going     : Boolean;
      Record_Results : Boolean;
      Missing_Files  : out Name_Vectors.Vector;
      Results        : out Dimension_Check.Cache.Result_Maps.Map;
      Failed         : out Boolean);
   --  Check every file of Files, in order, and record the findings with Dimension_Check.Reports. Units are looked up
   --  with Unit_Provider, or Libadalang's default provider if it is null. Missing_Files returns the simple names,
   --  sorted, of the sources that Ada's rules require but that could not be found; unless Keep_Going, the check stops
   --  after the file that required the first one. Failed is True if checking a file raised an unexpected exception,
   --  which is then printed to standard error, and the check stopped there.
   --
   --  If Record_Results, Results returns, by the name given in Files, the findings and dependencies of each file
   --  whose result may be reused (see Dimension_Check.Cache). A file with a syntax error, an internal error of the
   --  checker, or a dependency that could not be found is left out, so that it is checked again next time.

end Dimension_Check.Driver;
