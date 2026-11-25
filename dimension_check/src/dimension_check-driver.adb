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

with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Directories;
with Ada.Exceptions;        use Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO;           use Ada.Text_IO;
with Dimension_Check.Reports;
with Langkit_Support.Text;  use Langkit_Support.Text;
with Libadalang.Common;     use Libadalang.Common;

package body Dimension_Check.Driver is

   package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);

   Missing : Name_Sets.Set;
   --  The simple names of the sources that Ada's rules require but that could not be found.

   Stopping : Boolean := False;
   --  Whether the check stops after the file being checked.

   procedure Record_Result
     (File    : String;
      Unit    : Analysis_Unit;
      Found   : Reports.Finding_Vectors.Vector;
      Results : in out Cache.Result_Maps.Map);
   --  Add the result of checking Unit, the unit of File, whose findings are Found, to Results if it may be reused.

   procedure Record_Result
     (File    : String;
      Unit    : Analysis_Unit;
      Found   : Reports.Finding_Vectors.Vector;
      Results : in out Cache.Result_Maps.Map)
   is
      Result   : Cache.Unit_Result := (Findings => Found, others => <>);
      Complete : Boolean := True;

      procedure Add_Dependencies (Item : Compilation_Unit);
      --  Add the files of the units Item depends on, or clear Complete if one of them is not a file.

      procedure Add_Dependencies (Item : Compilation_Unit) is
      begin
         for Dependency of Item.P_Unit_Dependencies loop
            declare
               Name : constant String := Dependency.Unit.Get_Filename;
            begin
               if Ada.Directories.Simple_Name (Name) = "__standard" then
                  --  Libadalang's own package Standard, which changes only with the checker.
                  null;
               elsif not Ada.Directories.Exists (Name)
                 or else Ada.Directories.Kind (Name) not in Ada.Directories.Ordinary_File
               then
                  Complete := False;
               elsif Name /= Unit.Get_Filename and then not Result.Dependencies.Contains (Name) then
                  Result.Dependencies.Append (Name);
               end if;
            end;
         end loop;
      end Add_Dependencies;

   begin
      if Unit.Root.Is_Null or else Unit.Has_Diagnostics then
         return;
      end if;

      for Item of Found loop
         if Ada.Strings.Fixed.Index (Item.Message, "internal error in dimension_check") > 0 then
            return;
         end if;
      end loop;

      begin
         case Unit.Root.Kind is
            when Ada_Compilation_Unit =>
               Add_Dependencies (Unit.Root.As_Compilation_Unit);

            when Ada_Compilation_Unit_List =>
               for Item of Unit.Root.As_Compilation_Unit_List loop
                  Add_Dependencies (Item.As_Compilation_Unit);
               end loop;

            when others =>
               Complete := False;
         end case;
      exception
         when Property_Error =>
            Complete := False;
      end;

      if Complete then
         Results.Include (File, Result);
      end if;
   end Record_Result;

   type Missing_File_Handler is new Event_Handler_Interface with record
      Keep_Going : Boolean;
   end record;
   --  Records the sources that Ada's rules require but that could not be found, and unless Keep_Going stops the check
   --  at the first one. Libadalang's command line handler exits the program there instead, from inside the query
   --  that needed the source.

   overriding
   procedure Unit_Requested_Callback
     (Self               : in out Missing_File_Handler;
      Context            : Analysis_Context'Class;
      Name               : Text_Type;
      From               : Analysis_Unit'Class;
      Found              : Boolean;
      Is_Not_Found_Error : Boolean);

   overriding
   procedure Release (Self : in out Missing_File_Handler) is null;

   overriding
   procedure Unit_Requested_Callback
     (Self               : in out Missing_File_Handler;
      Context            : Analysis_Context'Class;
      Name               : Text_Type;
      From               : Analysis_Unit'Class;
      Found              : Boolean;
      Is_Not_Found_Error : Boolean)
   is
      pragma Unreferenced (Context, From);
   begin
      if Found or else not Is_Not_Found_Error then
         return;
      end if;

      declare
         Path : constant String := Image (Name);
      begin
         Missing.Include (Ada.Directories.Simple_Name (Path));
      exception
         when Ada.Directories.Name_Error =>
            Missing.Include (Path);
      end;

      if not Self.Keep_Going then
         Stopping := True;
      end if;
   end Unit_Requested_Callback;

   -----------------
   -- Check_Files --
   -----------------

   procedure Check_Files
     (Files          : Libadalang.Project_Provider.Filename_Vectors.Vector;
      Unit_Provider  : Unit_Provider_Reference;
      Charset        : String;
      Extras         : Extra_Check_Set;
      Keep_Going     : Boolean;
      Record_Results : Boolean;
      Missing_Files  : out Name_Vectors.Vector;
      Results        : out Dimension_Check.Cache.Result_Maps.Map;
      Failed         : out Boolean)
   is
      Handler : constant Event_Handler_Reference :=
        Create_Event_Handler_Reference (Missing_File_Handler'(Keep_Going => Keep_Going));

      Context : constant Analysis_Context :=
        Create_Context (Charset => Charset, Unit_Provider => Unit_Provider, Event_Handler => Handler);
      Check   : Checker;
      --  Declared after Context, so that it is finalized first, as it keeps units of Context.
   begin
      Missing.Clear;
      Stopping := False;
      Results := Dimension_Check.Cache.Result_Maps.Empty_Map;
      Failed := False;

      for Name of Files loop
         declare
            File : constant String := To_String (Name);
         begin
            declare
               Unit : constant Analysis_Unit := Context.Get_From_File (File);
            begin
               Check_Unit (Check, Unit, Extras);
               if Record_Results then
                  Record_Result (File, Unit, Findings (Check), Results);
               end if;
            end;
         exception
            when E : others =>
               Put_Line (Standard_Error, "Unhandled error for " & File & ": " & Exception_Information (E));
               Failed := True;
         end;

         exit when Failed or else Stopping;
      end loop;

      Missing_Files := Name_Vectors.Empty_Vector;
      for Name of Missing loop
         Missing_Files.Append (Name);
      end loop;
   end Check_Files;

end Dimension_Check.Driver;
