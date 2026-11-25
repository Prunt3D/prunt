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

with Ada.Calendar.Formatting;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Strings;              use Ada.Strings;
with Ada.Strings.Fixed;        use Ada.Strings.Fixed;
with Ada.Strings.Unbounded;    use Ada.Strings.Unbounded;
with Ada.Text_IO;              use Ada.Text_IO;
with Dimension_Check.Analysis; use Dimension_Check.Analysis;
with Dimension_Check.Cache;
with Dimension_Check.Driver;
with Dimension_Check.Reports;  use Dimension_Check.Reports;
with GNATCOLL.Opt_Parse;       use GNATCOLL.Opt_Parse;
with GNATCOLL.Traces;
with GNATCOLL.Utils;
with GPR2.Context;
with GPR2.Project.Tree;
with GPR2.Project.View;
with Libadalang.Analysis;      use Libadalang.Analysis;
with Libadalang.Common;
with Libadalang.Helpers;
with Libadalang.Project_Provider;

procedure Dimension_Check_Main is

   package Files_Vectors renames Libadalang.Project_Provider.Filename_Vectors;
   package Results renames Dimension_Check.Cache.Result_Maps;

   Parser : Argument_Parser :=
     Create_Argument_Parser
       (Help =>
          "Checks the physical dimensions of Ada code that declares them with Annotate aspects. Exits with a failure"
          & " status if any error is found, or any warning with --warnings-as-errors.");

   package Project_File is new
     Parse_Option
       (Parser,
        "-P",
        "--project",
        Arg_Type    => Unbounded_String,
        Default_Val => Null_Unbounded_String,
        Help        => "Project file to use. Without file arguments every source of its root project is checked.");

   package Scenario_Vars is new
     Parse_Option_List
       (Parser,
        Short      => "-X",
        Long       => "--scenario-variable",
        Arg_Type   => Unbounded_String,
        Accumulate => True,
        Help       => "Scenario variables to pass to the project file");

   package Target is new
     Parse_Option
       (Parser,
        Long        => "--target",
        Arg_Type    => Unbounded_String,
        Default_Val => Null_Unbounded_String,
        Help        => "Name of the target to use when loading the project");

   package RTS is new
     Parse_Option
       (Parser,
        Long        => "--RTS",
        Arg_Type    => Unbounded_String,
        Default_Val => Null_Unbounded_String,
        Help        => "Name of the runtime (RTS) to use when loading the project");

   package Config_File is new
     Parse_Option
       (Parser,
        Long        => "--config",
        Arg_Type    => Unbounded_String,
        Default_Val => Null_Unbounded_String,
        Help        => "Name of the configuration project file; not allowed with --target or --RTS");

   package Charset is new
     Parse_Option
       (Parser,
        "-C",
        "--charset",
        Arg_Type    => Unbounded_String,
        Default_Val => Null_Unbounded_String,
        Help        => "Charset to use for source decoding; by default the project's, else Latin-1");

   package Keep_Going is new
     Parse_Flag
       (Parser,
        Short => "-k",
        Long  => "--keep-going-on-missing-file",
        Help  =>
          "Warn about sources that cannot be found and check the rest. By default a missing source stops the check"
          & " with a failure status.");

   package GNAT_Compatible is new
     Parse_Flag
       (Parser,
        Long => "--gnat-compatible",
        Help =>
          "Make only the checks that GNAT's Dimension_System aspect makes, and treat a dimensionless subtype like the"
          & " root type of its system.");

   package Verbose is new
     Parse_Flag
       (Parser,
        Short => "-v",
        Long  => "--verbose",
        Help  => "Also list the constructs that could not be checked because Libadalang could not resolve them.");

   package Warnings_As_Errors is new
     Parse_Flag
       (Parser,
        Short => "-W",
        Long  => "--warnings-as-errors",
        Help  => "Exit with a failure status if any warning is found.");

   package Cache_File is new
     Parse_Option
       (Parser,
        Long        => "--cache",
        Arg_Type    => Unbounded_String,
        Default_Val => Null_Unbounded_String,
        Help        =>
          "Keep the results in this file, and reuse those of the sources that are unchanged since they were checked,"
          & " along with every unit they depend on");

   package Files is new
     Parse_Positional_Arg_List
       (Parser,
        Name        => "files",
        Arg_Type    => Unbounded_String,
        Help        => "Files to check instead of the sources of the project",
        Allow_Empty => True);

   procedure Fail;
   --  Make the program exit with a failure status.

   function Cache_Key return String;
   --  Return a hash of what checking a unit depends on besides the unit and its dependencies: the checker itself,
   --  the options that change its results, the current directory (findings name files relative to it), and the
   --  project files and the values of the external variables they read, which decide what file each unit name
   --  designates.

   procedure Fail is
   begin
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   Project  : GPR2.Project.Tree.Object;
   Provider : Unit_Provider_Reference;
   Sources  : Files_Vectors.Vector;
   Encoding : Unbounded_String;
   Extras   : Extra_Check_Set := [others => True];
   Missing  : Dimension_Check.Driver.Name_Vectors.Vector;
   Failed   : Boolean;

   Caching  : Boolean;
   Key      : Unbounded_String;
   Reused   : Dimension_Check.Cache.Result_Maps.Map;
   To_Check : Files_Vectors.Vector;
   Checked  : Dimension_Check.Cache.Result_Maps.Map;

   function Cache_Key return String is
      Text : Unbounded_String;

      procedure Add (Item : String);

      procedure Add (Item : String) is
      begin
         Append (Text, Item & ASCII.LF);
      end Add;

   begin
      Add ("dimension_check cache key 1");

      begin
         --  The executable that is running, which changes whenever the checker or Libadalang does.
         Add
           (Ada.Directories.Size ("/proc/self/exe")'Image
            & " "
            & Ada.Calendar.Formatting.Image (Ada.Directories.Modification_Time ("/proc/self/exe")));
      exception
         when others =>
            --  Without a way to recognize the executable, never reuse results.
            Add
              ("unknown executable "
               & Ada.Calendar.Formatting.Image (Ada.Calendar.Clock, Include_Time_Fraction => True));
      end;

      Add (Ada.Directories.Current_Directory);
      Add (GNAT_Compatible.Get'Image);
      Add (To_String (Encoding));
      Add (To_String (Project_File.Get));
      Add (To_String (Target.Get));
      Add (To_String (RTS.Get));
      Add (To_String (Config_File.Get));
      for Variable of Scenario_Vars.Get loop
         Add (To_String (Variable));
      end loop;

      if Project.Is_Defined then
         --  The values of the external variables that the project files read, given with -X or taken from the
         --  environment, decide what file a unit designates as much as the project files do: one can select a source
         --  directory.
         declare
            Context : constant GPR2.Context.Object := Project.Context;
         begin
            for C in Context.Iterate loop
               Add
                 ("external "
                  & String (GPR2.Context.Key_Value.Key (C))
                  & "="
                  & GPR2.Context.Key_Value.Element (C));
            end loop;
         end;

         for View of Project.Ordered_Views loop
            declare
               Path : constant String := View.Path_Name.String_Value;
            begin
               Add (Path & " " & Dimension_Check.Cache.File_Hash (Path));
            exception
               when others =>
                  --  A view without a file of its own, such as the runtime's.
                  null;
            end;
         end loop;
      end if;

      return Dimension_Check.Cache.Text_Hash (To_String (Text));
   end Cache_Key;

begin
   GNATCOLL.Traces.Parse_Config_File;

   if not Parser.Parse then
      --  Parse has reported the error. A check that does not run must not look like one that passed.
      Fail;
      return;
   end if;

   if GNAT_Compatible.Get then
      Extras := [others => False];
   end if;

   Encoding := Charset.Get;

   if Length (Project_File.Get) > 0 then
      begin
         Libadalang.Helpers.Load_Project
           (Project_File  => To_String (Project_File.Get),
            Scenario_Vars => GNATCOLL.Utils.Unbounded_String_Array (Scenario_Vars.Get),
            Target        => To_String (Target.Get),
            RTS           => To_String (RTS.Get),
            Config_File   => To_String (Config_File.Get),
            Project       => Project);
         Provider := Libadalang.Helpers.Project_To_Provider (Project);
      exception
         when others =>
            --  Libadalang has already printed why, if it knows.
            Put_Line (Standard_Error, "dimension_check: cannot load the project " & To_String (Project_File.Get));
            Fail;
            return;
      end;

      if Length (Encoding) = 0 then
         Encoding := To_Unbounded_String (Libadalang.Project_Provider.Default_Charset_From_Project (Project));
      end if;
   elsif Length (Target.Get) > 0 or else Length (RTS.Get) > 0 or else Length (Config_File.Get) > 0 then
      Put_Line (Standard_Error, "dimension_check: --target, --RTS and --config require -P");
      Fail;
      return;
   end if;

   if Files.Get'Length > 0 then
      for F of Files.Get loop
         Sources.Append (F);
      end loop;
   elsif Length (Project_File.Get) > 0 then
      Sources := Libadalang.Project_Provider.Source_Files (Project, Libadalang.Project_Provider.Root_Project);
   end if;

   if Sources.Is_Empty then
      Put_Line (Standard_Error, "No source file to process");
   end if;

   if Length (Encoding) = 0 then
      Encoding := To_Unbounded_String (Libadalang.Common.Default_Charset);
   end if;

   Caching := Length (Cache_File.Get) > 0;

   if Caching then
      Key := To_Unbounded_String (Cache_Key);

      declare
         Previous : constant Dimension_Check.Cache.Result_Maps.Map :=
           Dimension_Check.Cache.Load (To_String (Cache_File.Get), To_String (Key));
      begin
         for Source of Sources loop
            declare
               Name : constant String := Ada.Directories.Full_Name (To_String (Source));
            begin
               if Previous.Contains (Name) then
                  Reused.Include (Name, Previous (Name));
                  for Item of Previous (Name).Findings loop
                     Dimension_Check.Reports.Add (Item);
                  end loop;
               else
                  To_Check.Append (To_Unbounded_String (Name));
                  Dimension_Check.Cache.Remember_Contents (Name);
               end if;
            end;
         end loop;
      end;
      Dimension_Check.Cache.Start_Analysis;
   else
      To_Check := Sources;
   end if;

   Dimension_Check.Driver.Check_Files
     (Files          => To_Check,
      Unit_Provider  => Provider,
      Charset        => To_String (Encoding),
      Extras         => Extras,
      Keep_Going     => Keep_Going.Get,
      Record_Results => Caching,
      Missing_Files  => Missing,
      Results        => Checked,
      Failed         => Failed);

   if Caching then
      if Natural (Reused.Length) > 0 then
         Put_Line
           (Standard_Error,
            "dimension_check: reused the results of"
            & Reused.Length'Image
            & " unchanged source(s), checked"
            & To_Check.Length'Image);
      end if;

      --  A missing source or a failed check leaves results that may be incomplete, so keep the previous cache then.
      if Missing.Is_Empty and then not Failed then
         for C in Checked.Iterate loop
            Reused.Include (Results.Key (C), Results.Element (C));
         end loop;
         Dimension_Check.Cache.Save (To_String (Cache_File.Get), To_String (Key), Reused);
      end if;
   end if;

   for Name of Missing loop
      Put_Line (Standard_Error, (if Keep_Going.Get then "WARNING: " else "ERROR: ") & "File " & Name & " not found");
   end loop;

   if not Missing.Is_Empty and then not Keep_Going.Get then
      --  The check stopped early, and constructs depending on the missing sources were not resolved.
      Fail;
      return;
   end if;

   if Failed then
      Fail;
   end if;

   declare
      Errors     : constant Natural := Dimension_Check.Reports.Count (Error);
      Warnings   : constant Natural := Dimension_Check.Reports.Count (Warning);
      Unresolved : constant Natural := Dimension_Check.Reports.Count (Note);
   begin
      Print_All (Show_Notes => Verbose.Get);

      if Errors > 0 or else Warnings > 0 then
         Put_Line
           (Standard_Error,
            Trim (Errors'Image, Both) & " dimension error(s), " & Trim (Warnings'Image, Both) & " warning(s).");
      end if;

      if Unresolved > 0 and then not Verbose.Get then
         Put_Line
           (Standard_Error,
            Trim (Unresolved'Image, Both)
            & " construct(s) not checked because Libadalang could not resolve them; use -v to list them.");
      end if;

      if Errors > 0 or else (Warnings > 0 and then Warnings_As_Errors.Get) then
         Fail;
      end if;
   end;
end Dimension_Check_Main;
