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

--  This was too unwieldy for a makefile since it does not really follow makefile rules.

pragma Ada_2022;

with Ada.Calendar;          use Ada.Calendar;
with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Vectors;
with Ada.Directories;       use Ada.Directories;
with Ada.Environment_Variables;
with Ada.Exceptions;        use Ada.Exceptions;
with Ada.Strings;
with Ada.Strings.Fixed;     use Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;           use Ada.Text_IO;
with GNAT.Expect;
with GNAT.OS_Lib;           use GNAT.OS_Lib;
with GNAT.SHA256;

procedure Prebuild is

   subtype String_Access is GNAT.OS_Lib.String_Access;

   package String_Vectors is new Ada.Containers.Indefinite_Vectors (Index_Type => Positive, Element_Type => String);

   Working_Dir : constant String := Current_Directory;

   function Join_Path (Parts : String_Vectors.Vector) return String;
   --  Join path parts with the OS path separator.

   function Alire_Configuration (Name : String) return String;
   --  The value of the string variable `Name` in config/prunt_config.gpr, the configuration that Alire generates for
   --  this build, or "" if it has none.

   function Needs_Rebuild (Target : String; Sources : String_Vectors.Vector) return Boolean;
   --  True if `Target` does not exist or any source in `Sources` is newer than it. The prebuild binary is always
   --  included.

   procedure Run (Program : String; Args : String_Vectors.Vector; Dir : String := "");
   --  Run Program with `Args`, optionally changing to `Dir` first.

   procedure Collect_Files (Dir : String; Result : in out String_Vectors.Vector; Recursive : Boolean := False);
   --  Append all file paths under `Dir` to `Result`.

   procedure Collect_Directories (Dir : String; Result : in out String_Vectors.Vector; Recursive : Boolean := False);
   --  Append all directory paths under `Dir` to `Result`.

   procedure Collect_Files_Containing
     (Dir : String; Needle : String; Result : in out String_Vectors.Vector; Recursive : Boolean := False);
   --  Append all file paths under `Dir` that contain `Needle` to `Result`.

   procedure Prepend_To_File (Path : String; Prefix : String);
   --  Prepend `Prefix` to the file at `Path`.

   procedure Replace_File (Source : String; Target : String);
   --  Move the complete file `Source` to `Target`, replacing any existing `Target`. An interruption leaves `Target`
   --  either as it was, missing, or replaced, never partially written.

   Scratch_Suffix : constant String := ".prebuild-tmp";
   --  The suffix of the temporary files of Copy_Into_Place, which no file that it copies may have.

   procedure Copy_Into_Place (Source : String; Target : String);
   --  Copy `Source` to `Target` with a fresh modification time. The copy is written under a temporary name next to
   --  `Target` first, `Target` & `Scratch_Suffix`, so an interrupted copy cannot leave a truncated `Target` that looks
   --  newer than `Source`.

   procedure Start_Stamp (Path : String);
   --  Start a step whose completion the stamp file at `Path` records: delete the stamp, and create the file that
   --  Finish_Stamp moves into its place, `Path` & `Scratch_Suffix`. That file's modification time is the start of the
   --  step, so a source that changes while the step runs is newer than the stamp and runs the step again next time.

   procedure Finish_Stamp (Path : String);
   --  Record that the step started by Start_Stamp (`Path`) finished.

   function Join_Path (Parts : String_Vectors.Vector) return String is
      Result : Unbounded_String;
   begin
      for Part of Parts loop
         if Length (Result) > 0 then
            Append (Result, Directory_Separator);
         end if;
         Append (Result, Part);
      end loop;
      return To_String (Result);
   end Join_Path;

   function Alire_Configuration (Name : String) return String is
      Path : constant String := Join_Path ([Working_Dir, "config", "prunt_config.gpr"]);
      File : File_Type;
   begin
      if not Exists (Path) then
         return "";
      end if;

      Open (File, In_File, Path);
      while not End_Of_File (File) loop
         declare
            Line  : constant String := Trim (Get_Line (File), Ada.Strings.Both);
            First : constant Natural := Index (Line, """");
            Last  : constant Natural := (if First = 0 then 0 else Index (Line (First + 1 .. Line'Last), """"));
         begin
            if Line'Length > Name'Length
              and then Line (Line'First .. Line'First + Name'Length - 1) = Name
              and then Line (Line'First + Name'Length) in ' ' | ':'
              and then Last /= 0
            then
               Close (File);
               return Line (First + 1 .. Last - 1);
            end if;
         end;
      end loop;
      Close (File);
      return "";
   end Alire_Configuration;

   function Needs_Rebuild (Target : String; Sources : String_Vectors.Vector) return Boolean is
   begin
      if not Exists (Target) then
         Put_Line ("Rebuilding because target does not exist: " & Target'Image);
         return True;
      end if;

      for S of Sources loop
         if not Exists (S) then
            raise Constraint_Error with "Source not found: " & S;
         end if;

         if Modification_Time (S) > Modification_Time (Target) then
            Put_Line ("Rebuilding target " & Target'Image & " because source is newer: " & S'Image);
            return True;
         end if;
      end loop;

      if Modification_Time (Join_Path ([Working_Dir, "prebuild"])) > Modification_Time (Target) then
         Put_Line ("Rebuilding target " & Target'Image & " because prebuild binary is newer.");
         return True;
      end if;

      return False;
   end Needs_Rebuild;

   procedure Run (Program : String; Args : String_Vectors.Vector; Dir : String := "") is
      Prog_Path : constant String_Access := Locate_Exec_On_Path (Program);
      Old_Dir   : constant String := Current_Directory;
      Status    : Integer;
   begin
      if Prog_Path = null then
         raise Program_Error with "Cannot find on path: " & Program;
      end if;

      Put (Program);
      for A of Args loop
         Put (" " & A);
      end loop;
      Put_Line ("");

      if Dir /= "" then
         Set_Directory (Dir);
      end if;
      Status := Spawn (Prog_Path.all, [for A of Args => new String'(A)]);
      --  We could avoid allocation and memory leaks here, but it really does not matter.
      if Dir /= "" then
         Set_Directory (Old_Dir);
      end if;
      if Status /= 0 then
         raise Program_Error with Program & " exited with status" & Status'Image;
      end if;
   end Run;

   procedure Collect_Files (Dir : String; Result : in out String_Vectors.Vector; Recursive : Boolean := False) is
      Search : Search_Type;
      Ent    : Directory_Entry_Type;
   begin
      Start_Search
        (Search    => Search,
         Directory => Dir,
         Pattern   => "",
         Filter    => [Ordinary_File => True, Directory => Recursive, others => False]);

      while More_Entries (Search) loop
         Get_Next_Entry (Search, Ent);
         case Kind (Ent) is
            when Directory     =>
               if Simple_Name (Ent) not in "." | ".." then
                  Collect_Files (Full_Name (Ent), Result, Recursive);
                  --  TODO: Does GNAT have some kind of built-in traversal which avoids . and ..?

               end if;

            when Ordinary_File =>
               Result.Append (Full_Name (Ent));

            when others        =>
               null;
         end case;
      end loop;
      End_Search (Search);
   end Collect_Files;

   procedure Collect_Directories (Dir : String; Result : in out String_Vectors.Vector; Recursive : Boolean := False) is
      Search : Search_Type;
      Ent    : Directory_Entry_Type;
   begin
      Start_Search
        (Search    => Search,
         Directory => Dir,
         Pattern   => "",
         Filter    => [Directory => True, others => False]);

      while More_Entries (Search) loop
         Get_Next_Entry (Search, Ent);
         if Kind (Ent) = Directory and then Simple_Name (Ent) not in "." | ".." then
            Result.Append (Full_Name (Ent));
            if Recursive then
               Collect_Directories (Full_Name (Ent), Result, Recursive);
            end if;
         end if;
      end loop;
      End_Search (Search);
   end Collect_Directories;

   procedure Collect_Files_Containing
     (Dir : String; Needle : String; Result : in out String_Vectors.Vector; Recursive : Boolean := False)
   is
      All_Files : String_Vectors.Vector;
   begin
      Collect_Files (Dir, All_Files, Recursive => Recursive);

      for F of All_Files loop
         declare
            File  : File_Type;
            Found : Boolean := False;
         begin
            Open (File, In_File, F);
            while not End_Of_File (File) and then not Found loop
               if Index (Get_Line (File), Needle) /= 0 then
                  Found := True;
               end if;
            end loop;
            Close (File);

            if Found then
               Result.Append (F);
            end if;
         end;
      end loop;
   end Collect_Files_Containing;

   procedure Prepend_To_File (Path : String; Prefix : String) is
      Content : Unbounded_String;
      File    : File_Type;
   begin
      Open (File, In_File, Path);
      while not End_Of_File (File) loop
         Append (Content, Get_Line (File) & ASCII.LF);
      end loop;
      Close (File);

      Create (File, Out_File, Path);
      Put (File, Prefix);
      Put (File, To_String (Content));
      Close (File);
   end Prepend_To_File;

   procedure Replace_File (Source : String; Target : String) is
   begin
      --  Ada.Directories.Rename does not overwrite an existing file.
      if Exists (Target) then
         Delete_File (Target);
      end if;
      Rename (Source, Target);
   end Replace_File;

   procedure Copy_Into_Place (Source : String; Target : String) is
      Temp : constant String := Target & Scratch_Suffix;
   begin
      Copy_File (Source, Temp, "mode=overwrite,preserve=no_attributes");
      Replace_File (Temp, Target);
   end Copy_Into_Place;

   procedure Start_Stamp (Path : String) is
      File : File_Type;
   begin
      if Exists (Path) then
         Delete_File (Path);
      end if;
      if Exists (Path & Scratch_Suffix) then
         Delete_File (Path & Scratch_Suffix);
      end if;
      Create (File, Out_File, Path & Scratch_Suffix);
      Close (File);
   end Start_Stamp;

   procedure Finish_Stamp (Path : String) is
   begin
      Replace_File (Path & Scratch_Suffix, Path);
   end Finish_Stamp;

   procedure Ensure_Submodules is
      procedure Ensure_Submodule (Path : String; Required_Files : String_Vectors.Vector);

      procedure Ensure_Submodule (Path : String; Required_Files : String_Vectors.Vector) is
         Inputs_Present : Boolean := True;
      begin
         Run ("git", ["submodule", "update", "--init", Path]);
      exception
         when Program_Error =>
            for F of Required_Files loop
               if not Exists (F) then
                  Inputs_Present := False;
                  exit;
               end if;
            end loop;

            if Inputs_Present then
               Put_Line ("Ignoring " & Path & " submodule update failure because build inputs are already present.");
            else
               raise;
            end if;
      end Ensure_Submodule;

      Uplot_Dist                 : constant String := Join_Path ([Working_Dir, "html", "uplot", "dist"]);
      Uplot_ESM_JS               : constant String := Join_Path ([Uplot_Dist, "uPlot.esm.js"]);
      Uplot_Types                : constant String := Join_Path ([Uplot_Dist, "uPlot.d.ts"]);
      GNATCOLL_Modifications_Src : constant String := Join_Path ([Working_Dir, "gnatcoll_modifications_src"]);
      Prunt_JSON_Spec            : constant String := Join_Path ([GNATCOLL_Modifications_Src, "prunt-json.ads"]);
      Prunt_JSON_Body            : constant String := Join_Path ([GNATCOLL_Modifications_Src, "prunt-json.adb"]);
      Prunt_LSP_Spec             : constant String :=
        Join_Path ([GNATCOLL_Modifications_Src, "prunt-limited_shared_pointers.ads"]);
      Prunt_LSP_Body             : constant String :=
        Join_Path ([GNATCOLL_Modifications_Src, "prunt-limited_shared_pointers.adb"]);
   begin
      Ensure_Submodule (Join_Path (["html", "uplot"]), [Uplot_ESM_JS, Uplot_Types]);
      Ensure_Submodule
        (Join_Path (["gnatcoll_modifications_src"]),
         [Prunt_JSON_Spec, Prunt_JSON_Body, Prunt_LSP_Spec, Prunt_LSP_Body]);
   end Ensure_Submodules;

   procedure Build_Html_Dist is
      Src_Base   : constant String := Join_Path ([Working_Dir, "html", "src"]);
      Dist_Base  : constant String := Join_Path ([Working_Dir, "html", "dist"]);
      Tsc_Stamp  : constant String := Join_Path ([Working_Dir, ".tsc_stamp"]);
      Src_Dirs   : String_Vectors.Vector;
      Src_Files  : String_Vectors.Vector;
      Ts_Files   : String_Vectors.Vector;
      Ts_Outputs : String_Vectors.Vector;
      Run_Tsc    : Boolean;
   begin
      if not Exists (Dist_Base) then
         Create_Directory (Dist_Base);
      end if;

      Collect_Directories (Src_Base, Src_Dirs, Recursive => True);
      Collect_Files (Src_Base, Src_Files, Recursive => True);

      --  Files are copied with Copy_Into_Place. A temporary file that an interrupted copy leaves in html/dist has no
      --  source, so Clean_Dist_Stale deletes it before it can be embedded. A source named like one would collide with
      --  the temporary file of another, so none may be.

      declare
         Sources : constant String_Vectors.Vector := String_Vectors."&" (Src_Dirs, Src_Files);
      begin
         for S of Sources loop
            if Tail (S, Scratch_Suffix'Length) = Scratch_Suffix then
               raise Program_Error with S & ": the suffix " & Scratch_Suffix & " is reserved for temporary files";
            end if;
         end loop;
      end;

      for S of Src_Dirs loop
         declare
            Rel  : constant String :=
              S (S'First + Src_Base'Length + String'("" & Directory_Separator)'Length .. S'Last);
            Dest : constant String := Join_Path ([Dist_Base, Rel]);
         begin
            if not Exists (Dest) then
               Put_Line ("Creating directory " & Rel);
               Create_Path (Dest);
            end if;
         end;
      end loop;

      for S of Src_Files loop
         declare
            Rel  : constant String :=
              S (S'First + Src_Base'Length + String'("" & Directory_Separator)'Length .. S'Last);
            Dest : constant String := Join_Path ([Dist_Base, Rel]);
         begin
            if not Exists (Dest) or else Modification_Time (S) > Modification_Time (Dest) then
               Create_Path (Containing_Directory (Dest));
               Put_Line ("Copying " & Rel);
               Copy_Into_Place (S, Dest);
            end if;
            if Rel'Length >= 3 and then Rel (Rel'Last - 2 .. Rel'Last) = ".ts" then
               Ts_Files.Append (S);
               --  Declaration files have no outputs.
               if Rel'Length < 5 or else Rel (Rel'Last - 4 .. Rel'Last) /= ".d.ts" then
                  Ts_Outputs.Append (Join_Path ([Dist_Base, Rel (Rel'First .. Rel'Last - 3) & ".js"]));
                  Ts_Outputs.Append (Join_Path ([Dist_Base, Rel (Rel'First .. Rel'Last - 3) & ".js.map"]));
               end if;
            end if;
         end;
      end loop;

      Ts_Files.Append (Join_Path ([Working_Dir, "html", "tsconfig.json"]));
      Ts_Files.Append (Join_Path ([Working_Dir, "html", "uplot", "dist", "uPlot.d.ts"]));

      --  tsc writes its outputs one at a time, and still writes them when it reports errors, so an output newer than
      --  every source does not show that a run finished. A stamp written after a successful run is checked instead.
      Run_Tsc := Needs_Rebuild (Tsc_Stamp, Ts_Files);
      for O of Ts_Outputs loop
         exit when Run_Tsc;
         if not Exists (O) then
            Put_Line ("Rebuilding because tsc output does not exist: " & O'Image);
            Run_Tsc := True;
         end if;
      end loop;

      if Run_Tsc then
         Start_Stamp (Tsc_Stamp);
         Run ("tsc", [], Dir => Join_Path ([Working_Dir, "html"]));
         Finish_Stamp (Tsc_Stamp);
      end if;

      if not Exists (Join_Path ([Dist_Base, "uPlot.esm.js"]))
        or else
          Modification_Time (Join_Path ([Working_Dir, "html", "uplot", "dist", "uPlot.esm.js"]))
          > Modification_Time (Join_Path ([Dist_Base, "uPlot.esm.js"]))
      then
         Put_Line ("Copying uPlot.esm.js");
         Copy_Into_Place
           (Join_Path ([Working_Dir, "html", "uplot", "dist", "uPlot.esm.js"]),
            Join_Path ([Dist_Base, "uPlot.esm.js"]));
      end if;
   end Build_Html_Dist;

   procedure Clean_Dist_Stale is
      Src_Base   : constant String := Join_Path ([Working_Dir, "html", "src"]);
      Dist_Base  : constant String := Join_Path ([Working_Dir, "html", "dist"]);
      Dist_Files : String_Vectors.Vector;
      Removed    : Boolean := False;
   begin
      --  We do not clean up stale directories as ARE does not pick them up anyway.

      if not Exists (Dist_Base) then
         return;
      end if;

      Collect_Files (Dist_Base, Dist_Files, Recursive => True);

      for D of Dist_Files loop
         declare
            Rel  : constant String :=
              D (D'First + Dist_Base'Length + String'("" & Directory_Separator)'Length .. D'Last);
            Keep : Boolean := False;
         begin
            if Exists (Join_Path ([Src_Base, Rel])) then
               Keep := True;
            end if;

            if Rel'Length >= 3
              and then Rel (Rel'Last - 2 .. Rel'Last) = ".js"
              and then Exists (Join_Path ([Src_Base, Rel (Rel'First .. Rel'Last - 3) & ".ts"]))
            then
               Keep := True;
            end if;

            if Rel'Length >= 7
              and then Rel (Rel'Last - 6 .. Rel'Last) = ".js.map"
              and then Exists (Join_Path ([Src_Base, Rel (Rel'First .. Rel'Last - 7) & ".ts"]))
            then
               Keep := True;
            end if;

            if Rel = "uPlot.esm.js" then
               Keep := True;
            end if;

            if not Keep then
               Delete_File (D);
               Removed := True;
            end if;
         end;
      end loop;

      if Removed then
         declare
            Ada_Resources : constant String :=
              Join_Path ([Working_Dir, "generated_src_html", "prunt-web_server_resources.adb"]);
         begin
            if Exists (Ada_Resources) then
               Delete_File (Ada_Resources);
            end if;
         end;
      end if;
   end Clean_Dist_Stale;

   procedure Build_Ada_Resources is
      Unit_File : constant String := "prunt-web_server_resources";
      Output    : constant String := Join_Path ([Working_Dir, "generated_src_html"]);
      Target    : constant String := Join_Path ([Output, Unit_File & ".adb"]);
      Temp_Rel  : constant String := Join_Path (["obj", "web_server_resources"]);
      Temp      : constant String := Join_Path ([Working_Dir, Temp_Rel]);
      Sources   : String_Vectors.Vector;
      Pragma_1  : constant String :=
        "pragma Warnings (Off, ""array aggregate using () is an obsolescent syntax, use [] instead"");" & ASCII.LF;
      Pragma_2  : constant String :=
        "pragma Warnings (Off, ""subprogram body """"Get_Content"""" not in alphabetical order"");" & ASCII.LF;
      Pragma_3  : constant String := "pragma Style_Checks (Off);" & ASCII.LF;
   begin
      Collect_Files (Join_Path ([Working_Dir, "html", "dist"]), Sources, Recursive => True);
      Sources.Append (Join_Path ([Working_Dir, "html", "package.xml"]));

      if not Needs_Rebuild (Target, Sources) then
         return;
      end if;

      --  If this is interrupted, a partial or unprefixed body newer than every source would be skipped by
      --  Needs_Rebuild on every later run. The files are therefore generated in a scratch directory and copied into
      --  place once complete, with the body last so that a body newer than its sources is always complete. They are
      --  copied rather than renamed because obj may be on another file system than generated_src_html.
      if Exists (Temp) then
         Delete_Tree (Temp);
      end if;
      Create_Path (Temp);

      Run
        ("are",
         ["--lang=Ada",
          "-o",
          Temp_Rel,
          "--tmp=" & Join_Path ([Temp_Rel, "are-generator"]),
          "--content-only",
          "--name-access",
          "--rule=" & Join_Path (["html", "package.xml"]),
          Join_Path (["html", "dist"])]);
      Prepend_To_File (Join_Path ([Temp, Unit_File & ".adb"]), Pragma_1 & Pragma_2 & Pragma_3);

      Copy_Into_Place (Join_Path ([Temp, Unit_File & ".ads"]), Join_Path ([Output, Unit_File & ".ads"]));
      Copy_Into_Place (Join_Path ([Temp, Unit_File & ".adb"]), Target);
      Delete_Tree (Temp);
   end Build_Ada_Resources;

   procedure Build_Libadalang_Tool (Crate : String; Executables : String_Vectors.Vector; Cache_Variable : String) is
      --  Build the executables of the Libadalang-based tool crate in directory `Crate`, such as config_codegen.

      Target                  : constant String := Join_Path ([Working_Dir, Crate, "bin", Executables.First_Element]);
      Sources                 : String_Vectors.Vector;
      Src_Files               : String_Vectors.Vector;
      VSS_Extra_Old           : constant String := Getenv ("VSS_EXTRA_ALIRE_PREFIX").all;
      VSS_Text_Old            : constant String := Getenv ("VSS_TEXT_ALIRE_PREFIX").all;
      XMLAda_Old              : constant String := Getenv ("XMLADA_ALIRE_PREFIX").all;
      LibGPR_Old              : constant String := Getenv ("LIBGPR_ALIRE_PREFIX").all;
      LibGMP_Old              : constant String := Getenv ("LIBGMP_ALIRE_PREFIX").all;
      Libadalang_Prebuilt_Old : constant String := Getenv ("LIBADALANG_PREBUILT_ALIRE_PREFIX").all;
      GNATCOLL_Old            : constant String := Getenv ("GNATCOLL_ALIRE_PREFIX").all;
      GNATCOLL_Minimal_Old    : constant String := Getenv ("GNATCOLL_MINIMAL_ALIRE_PREFIX").all;
      GNAT_Native_Old         : constant String := Getenv ("GNAT_NATIVE_ALIRE_PREFIX").all;

      --  Building a tool means linking large executables against Libadalang, which dominates the build of a fresh
      --  checkout. Their output depends only on their own sources and on the host, so built executables are kept in a
      --  cache shared between checkouts, keyed by a hash of those sources and of the host's operating system,
      --  architecture and distribution, as Alire names them. The environment variable `Cache_Variable` overrides the
      --  cache directory, or disables the cache when set to "off".

      Cache_Format_Version : constant String := "2";
      --  Bump this to invalidate existing cache entries, e.g. if the way the tools are built changes outside their
      --  hashed sources.

      Cache_Entries_To_Keep : constant := 4;

      Owner_Marker : constant String := ".prunt-" & Crate & "-cache-entry";
      --  The file which makes a directory of the cache directory an entry of this tool's cache. The cache directory
      --  may be shared with other programs, or with the cache of another tool, so a directory without it is never
      --  restored from or deleted, whatever its name.

      Cache_Entry : Unbounded_String;
      --  The cache entry for the current sources, or "" if the cache is disabled.

      function Cache_Dir return String;
      --  The cache directory, or "" if the cache is disabled.

      function Sources_Hash return String;
      --  A hash of the host and of the contents and checkout-relative paths of `Sources`.

      function Restore_From_Cache (Entry_Dir : String) return Boolean;
      --  Copy cached executables into the `bin` directory of `Crate`. Returns False if the entry is missing or
      --  unusable.

      procedure Store_In_Cache (Entry_Dir : String);
      --  Copy the freshly built executables into a new cache entry and drop the least recently used entries.

      function Is_Cache_Entry (Dir : String) return Boolean;
      --  True if `Dir` is named by a digest and holds `Owner_Marker`.

      function Cache_Dir return String is
         package Env renames Ada.Environment_Variables;
      begin
         if Env.Exists (Cache_Variable) then
            declare
               Dir : constant String := Env.Value (Cache_Variable);
            begin
               return (if Dir = "off" then "" else Dir);
            end;
         elsif Env.Exists ("XDG_CACHE_HOME") and then Env.Value ("XDG_CACHE_HOME") /= "" then
            return Join_Path ([Env.Value ("XDG_CACHE_HOME"), "prunt", Crate]);
         elsif Env.Exists ("HOME") and then Env.Value ("HOME") /= "" then
            return Join_Path ([Env.Value ("HOME"), ".cache", "prunt", Crate]);
         else
            return "";
         end if;
      end Cache_Dir;

      function Sources_Hash return String is
         package Sorting is new String_Vectors.Generic_Sorting;

         Sorted : String_Vectors.Vector := Sources;
         Ctx    : GNAT.SHA256.Context := GNAT.SHA256.Initial_Context;
         Buffer : Ada.Streams.Stream_Element_Array (1 .. 65_536);
         Last   : Ada.Streams.Stream_Element_Offset;
         File   : Ada.Streams.Stream_IO.File_Type;
      begin
         Sorting.Sort (Sorted);
         GNAT.SHA256.Update
           (Ctx,
            "prunt-"
            & Translate (Crate, Ada.Strings.Maps.To_Mapping ("_", "-"))
            & "-cache-v"
            & Cache_Format_Version
            & ASCII.NUL);
         --  A cache directory may be shared by hosts which can not run each other's executables.
         GNAT.SHA256.Update
           (Ctx,
            Alire_Configuration ("Alire_Host_OS")
            & ASCII.NUL
            & Alire_Configuration ("Alire_Host_Arch")
            & ASCII.NUL
            & Alire_Configuration ("Alire_Host_Distro")
            & ASCII.NUL);

         for S of Sorted loop
            GNAT.SHA256.Update
              (Ctx,
               S (S'First + Working_Dir'Length .. S'Last) & ASCII.NUL & Ada.Directories.Size (S)'Image & ASCII.NUL);
            Ada.Streams.Stream_IO.Open (File, Ada.Streams.Stream_IO.In_File, S);
            while not Ada.Streams.Stream_IO.End_Of_File (File) loop
               Ada.Streams.Stream_IO.Read (File, Buffer, Last);
               GNAT.SHA256.Update (Ctx, Buffer (Buffer'First .. Last));
            end loop;
            Ada.Streams.Stream_IO.Close (File);
         end loop;

         return GNAT.SHA256.Digest (Ctx);
      end Sources_Hash;

      function Is_Cache_Entry (Dir : String) return Boolean is
         Name   : constant String := Simple_Name (Dir);
         Marker : constant String := Join_Path ([Dir, Owner_Marker]);
      begin
         --  An entry being stored has a suffix, so it is not an entry until it is renamed into place, marker and all.
         return
           Name'Length = 64
           and then (for all C of Name => C in '0' .. '9' | 'a' .. 'f')
           and then Exists (Marker)
           and then Kind (Marker) = Ordinary_File;
      end Is_Cache_Entry;

      function Restore_From_Cache (Entry_Dir : String) return Boolean is
         Bin_Dir : constant String := Join_Path ([Working_Dir, Crate, "bin"]);
      begin
         if not Is_Cache_Entry (Entry_Dir) then
            return False;
         end if;

         for E of Executables loop
            if not Exists (Join_Path ([Entry_Dir, E])) then
               return False;
            end if;
         end loop;

         Create_Path (Bin_Dir);
         for E of Executables loop
            declare
               Dest : constant String := Join_Path ([Bin_Dir, E]);
               Temp : constant String := Dest & ".tmp";
            begin
               --  Not preserving attributes gives the copy a fresh timestamp, so it is newer than its sources. Copying
               --  under a temporary name first means an interrupted copy cannot leave a truncated executable that
               --  looks up to date.
               Copy_File (Join_Path ([Entry_Dir, E]), Temp, "mode=overwrite,preserve=no_attributes");
               Set_Executable (Temp);
               Replace_File (Temp, Dest);
            end;
         end loop;

         --  Mark the entry as recently used.
         Set_File_Last_Modify_Time_Stamp (Entry_Dir, Current_Time);
         Put_Line ("Restored " & Crate & " from cache " & Entry_Dir'Image);
         return True;
      exception
         when Ex : others =>
            Put_Line
              ("Ignoring unusable " & Crate & " cache entry " & Entry_Dir'Image & ": " & Exception_Message (Ex));
            return False;
      end Restore_From_Cache;

      procedure Store_In_Cache (Entry_Dir : String) is
         Bin_Dir  : constant String := Join_Path ([Working_Dir, Crate, "bin"]);
         Temp_Dir : constant String :=
           Entry_Dir & ".tmp-" & Trim (Integer'Image (Pid_To_Integer (Current_Process_Id)), Ada.Strings.Left);

         procedure Drop_Old_Entries;
         --  Delete all but the `Cache_Entries_To_Keep` most recently used entries.

         procedure Drop_Old_Entries is
            Root    : constant String := Containing_Directory (Entry_Dir);
            Entries : String_Vectors.Vector;
         begin
            Collect_Directories (Root, Entries, Recursive => False);
            for I in reverse Entries.First_Index .. Entries.Last_Index loop
               if not Is_Cache_Entry (Entries (I)) then
                  Entries.Delete (I);
               end if;
            end loop;

            while Natural (Entries.Length) > Cache_Entries_To_Keep loop
               declare
                  Oldest : Positive := Entries.First_Index;
               begin
                  for I in Entries.First_Index .. Entries.Last_Index loop
                     if Modification_Time (Entries (I)) < Modification_Time (Entries (Oldest)) then
                        Oldest := I;
                     end if;
                  end loop;
                  Put_Line ("Dropping old " & Crate & " cache entry " & String'(Entries (Oldest))'Image);
                  Delete_Tree (Entries (Oldest));
                  Entries.Delete (Oldest);
               end;
            end loop;
         end Drop_Old_Entries;
      begin
         if Exists (Entry_Dir) then
            if not Is_Cache_Entry (Entry_Dir) then
               Put_Line ("Not caching " & Crate & ": " & Entry_Dir'Image & " exists but is not a cache entry");
            end if;
            return;
         end if;

         if Exists (Temp_Dir) then
            Delete_Tree (Temp_Dir);
         end if;
         Create_Path (Temp_Dir);
         for E of Executables loop
            Copy_File (Join_Path ([Bin_Dir, E]), Join_Path ([Temp_Dir, E]), "mode=overwrite,preserve=no_attributes");
            Set_Executable (Join_Path ([Temp_Dir, E]));
         end loop;

         declare
            Marker : File_Type;
         begin
            Create (Marker, Out_File, Join_Path ([Temp_Dir, Owner_Marker]));
            Put_Line (Marker, "Prunt's prebuild caches " & Crate & " in this directory and may delete it.");
            Close (Marker);
         end;

         --  Another checkout may have stored the same entry meanwhile, in which case the rename fails and ours goes.
         begin
            Rename (Temp_Dir, Entry_Dir);
            Put_Line ("Stored " & Crate & " in cache " & Entry_Dir'Image);
         exception
            when Ada.Directories.Use_Error =>
               Delete_Tree (Temp_Dir);
         end;

         Drop_Old_Entries;
      exception
         when Ex : others =>
            Put_Line ("Not caching " & Crate & ": " & Exception_Message (Ex));
            if Exists (Temp_Dir) then
               Delete_Tree (Temp_Dir);
            end if;
      end Store_In_Cache;
   begin
      Collect_Files (Join_Path ([Working_Dir, Crate, "src"]), Src_Files, Recursive => True);
      for F of Src_Files loop
         if F'Length >= 4 and then F (F'Last - 3 .. F'Last) in ".adb" | ".ads" then
            Sources.Append (F);
         end if;
      end loop;
      Sources.Append (Join_Path ([Working_Dir, Crate, "alire.toml"]));
      Sources.Append (Join_Path ([Working_Dir, Crate, Crate & ".gpr"]));

      if not Needs_Rebuild (Target, Sources) then
         return;
      end if;

      if Exists (Target) then
         --  Alire will sometimes do a full rebuild without updating the timestamp.
         Delete_File (Target);
      end if;

      declare
         Root : constant String := Cache_Dir;
      begin
         if Root /= "" then
            Cache_Entry := To_Unbounded_String (Join_Path ([Root, Sources_Hash]));
            if Restore_From_Cache (To_String (Cache_Entry)) then
               return;
            end if;
         end if;
      end;

      --  The nested Alire workspace may use different paths for dependencies inherited from the caller.
      Setenv ("VSS_EXTRA_ALIRE_PREFIX", "");
      Setenv ("VSS_TEXT_ALIRE_PREFIX", "");
      Setenv ("XMLADA_ALIRE_PREFIX", "");
      Setenv ("LIBGPR_ALIRE_PREFIX", "");
      Setenv ("LIBGMP_ALIRE_PREFIX", "");
      Setenv ("LIBADALANG_PREBUILT_ALIRE_PREFIX", "");
      Setenv ("GNATCOLL_ALIRE_PREFIX", "");
      Setenv ("GNATCOLL_MINIMAL_ALIRE_PREFIX", "");
      --  The prebuilt Libadalang bundle may require a different compiler from Prunt.
      Setenv ("GNAT_NATIVE_ALIRE_PREFIX", "");
      Run ("alr", ["--chdir=" & Crate, "build", "--development"]);
      Setenv ("VSS_EXTRA_ALIRE_PREFIX", VSS_Extra_Old);
      Setenv ("VSS_TEXT_ALIRE_PREFIX", VSS_Text_Old);
      Setenv ("XMLADA_ALIRE_PREFIX", XMLAda_Old);
      Setenv ("LIBGPR_ALIRE_PREFIX", LibGPR_Old);
      Setenv ("LIBGMP_ALIRE_PREFIX", LibGMP_Old);
      Setenv ("LIBADALANG_PREBUILT_ALIRE_PREFIX", Libadalang_Prebuilt_Old);
      Setenv ("GNATCOLL_ALIRE_PREFIX", GNATCOLL_Old);
      Setenv ("GNATCOLL_MINIMAL_ALIRE_PREFIX", GNATCOLL_Minimal_Old);
      Setenv ("GNAT_NATIVE_ALIRE_PREFIX", GNAT_Native_Old);

      if Length (Cache_Entry) > 0 then
         Store_In_Cache (To_String (Cache_Entry));
      end if;
   end Build_Libadalang_Tool;

   procedure Run_Config_Codegen is
      Stamp   : constant String := Join_Path ([Working_Dir, ".config_codegen_stamp"]);
      Sources : String_Vectors.Vector;
   begin
      Sources.Append (Join_Path ([Working_Dir, "prunt.gpr"]));
      Sources.Append (Join_Path ([Working_Dir, "alire.toml"]));
      Sources.Append (Join_Path ([Working_Dir, "config_codegen", "bin", "config_codegen"]));
      Collect_Files_Containing (Join_Path ([Working_Dir, "src"]), "Prunt_Config", Sources, Recursive => True);

      if not Needs_Rebuild (Stamp, Sources) then
         return;
      end if;

      Start_Stamp (Stamp);
      Run (Join_Path (["config_codegen", "bin", "config_codegen"]), ["-P", "prunt.gpr"]);
      Finish_Stamp (Stamp);
   end Run_Config_Codegen;

   procedure Run_Dimension_Check is
      --  The compiler does not check physical dimensions, so every build runs dimension_check over Prunt's sources
      --  when they change. Its cache keeps the results of the sources that did not change, together with the units
      --  they depend on, so only the others are checked again. See dimension_check/README.md.

      Profile       : constant String := Alire_Configuration ("Build_Profile");
      Configuration : constant String :=
        "-" & Profile & (if Alire_Configuration ("Enable_Test_Mocks") = "True" then "-mocked" else "");
      --  Named as prunt.gpr names its object directories. The test crate builds Prunt with its mocked sources, which a
      --  check of the ordinary ones does not read, and the cache's key covers the configuration Alire generates, so
      --  each configuration has a stamp and a cache of its own.

      Stamp     : constant String := Join_Path ([Working_Dir, ".dimension_check_stamp" & Configuration]);
      Cache     : constant String := Join_Path ([Working_Dir, ".dimension_check_cache" & Configuration]);
      Sources   : String_Vectors.Vector;
      All_Files : String_Vectors.Vector;
      Arguments : String_Vectors.Vector := ["-P", "prunt.gpr", "--cache", Cache];
   begin
      Sources.Append (Join_Path ([Working_Dir, "prunt.gpr"]));
      Sources.Append (Join_Path ([Working_Dir, "alire.toml"]));
      Sources.Append (Join_Path ([Working_Dir, "dimension_check", "bin", "dimension_check"]));
      Collect_Files (Join_Path ([Working_Dir, "src"]), All_Files, Recursive => True);
      Collect_Files (Join_Path ([Working_Dir, "generated_src_modules"]), All_Files, Recursive => True);
      for F of All_Files loop
         if F'Length >= 4 and then F (F'Last - 3 .. F'Last) in ".adb" | ".ads" then
            Sources.Append (F);
         end if;
      end loop;

      if not Needs_Rebuild (Stamp, Sources) then
         return;
      end if;

      --  A validation build makes warnings errors, as it does the compiler's.
      if Profile = "validation" then
         Arguments.Append ("-W");
      end if;

      Start_Stamp (Stamp);
      Run (Join_Path (["dimension_check", "bin", "dimension_check"]), Arguments);
      Finish_Stamp (Stamp);
   end Run_Dimension_Check;

   procedure Check_Proved_Elementary_Calls is
      --  GNATprove takes two calls of an elementary function with equal arguments to give equal results, which GCC
      --  breaks for an instance of Ada.Numerics.Generic_Elementary_Functions by evaluating a call at compile time or
      --  vectorizing a loop of them. The proved units (those which prove.sh proves) therefore call only the square
      --  root of such an instance, which is correctly rounded wherever it is computed, and every other elementary
      --  function through Opaque_Math. See docs/floating_point.md. This rejects a line of a proved unit which names
      --  an instance other than to call its square root, or which names a package of elementary functions other than
      --  where the two Elementary units instantiate them. It reads text, so it catches the usual ways of reaching a
      --  function, such as a call, a use clause or a renaming, not every way the language allows.

      use Ada.Characters.Handling;

      Instantiating_Units : constant array (1 .. 2) of String_Access :=
        [new String'("prunt-motion_planner-stereographic_kernel-elementary.ads"),
         new String'("prunt-motion_planner-trajectory-elementary.ads")];

      function Is_Proved (Name : String) return Boolean
      is (Name'Length > 4
          and then Name (Name'Last - 3 .. Name'Last) in ".adb" | ".ads"
          and then
            (Name in "prunt-motion_planner-reals.ads" | "prunt-motion_planner-reals.adb"
             or else Index (Name, "prunt-motion_planner-trajectory") = Name'First
             or else Index (Name, "prunt-motion_planner-stereographic_") = Name'First
             or else Index (Name, "prunt-lapack") = Name'First));

      All_Files  : String_Vectors.Vector;
      Violations : Natural := 0;
   begin
      Collect_Files (Join_Path ([Working_Dir, "src"]), All_Files);
      for F of All_Files loop
         if Is_Proved (Simple_Name (F)) then
            declare
               Instantiates : constant Boolean :=
                 (for some U of Instantiating_Units => Simple_Name (F) = U.all);
               File         : File_Type;
               Line_Number  : Natural := 0;
            begin
               Open (File, In_File, F);
               while not End_Of_File (File) loop
                  declare
                     Raw     : constant String := Get_Line (File);
                     Comment : constant Natural := Index (Raw, "--");
                     Text    : constant String :=
                       To_Lower (if Comment = 0 then Raw else Raw (Raw'First .. Comment - 1));

                     procedure Reject (Message : String);
                     --  Report this line.

                     procedure Reject (Message : String) is
                     begin
                        Put_Line
                          (Standard_Error,
                           F & ":" & Line_Number'Image (2 .. Line_Number'Image'Last) & ": " & Message);
                        Violations := Violations + 1;
                     end Reject;

                     procedure Check_Instance (Name : String);
                     --  Reject each mention of the instance Name which is not a call of its square root.

                     procedure Check_Instance (Name : String) is
                        From : Natural := Text'First;
                        At_Name : Natural;
                     begin
                        loop
                           At_Name := Index (Text (From .. Text'Last), Name);
                           exit when At_Name = 0;
                           declare
                              After : constant Natural := At_Name + Name'Length;
                           begin
                              if not (Index (Text (After .. Text'Last), ".sqrt") = After
                                      or else (Instantiates and then Index (Text, "package " & Name & " is new") /= 0))
                              then
                                 Reject
                                   ("a proved unit may call only Sqrt of an elementary functions instance, and the "
                                    & "rest through Opaque_Math");
                              end if;
                              From := After;
                           end;
                        end loop;
                     end Check_Instance;

                     Package_Name : constant Natural := Index (Text, "elementary_functions");
                  begin
                     Line_Number := Line_Number + 1;
                     Check_Instance ("dimensionless_math");
                     Check_Instance ("dimensioned_float_math");
                     if Package_Name /= 0
                       and then not Instantiates
                       and then not (Package_Name > Text'First + 6
                                     and then Text (Package_Name - 7 .. Package_Name - 1) = "opaque_")
                     then
                        Reject ("only the Elementary units of a proved subsystem may name elementary functions");
                     end if;
                     if Index (Text, "ada.numerics.aux") /= 0 then
                        Reject ("a proved unit may not call the library's elementary functions directly");
                     end if;
                  end;
               end loop;
               Close (File);
            end;
         end if;
      end loop;
      if Violations > 0 then
         raise Program_Error
           with Violations'Image & " proved-unit line(s) reach elementary functions other than through Opaque_Math";
      end if;
   end Check_Proved_Elementary_Calls;

begin
   if Ada.Environment_Variables.Value ("PRUNT_SKIP_PRE_BUILD", "false") = "true" then
      Put_Line ("Skipping prebuild due to PRUNT_SKIP_PRE_BUILD=true");
      return;
   end if;

   Ensure_Submodules;
   Build_Html_Dist;
   Clean_Dist_Stale;
   Build_Ada_Resources;
   Build_Libadalang_Tool
     ("config_codegen", ["config_codegen", "package_subprogram_audit"], "PRUNT_CONFIG_CODEGEN_CACHE");
   Run_Config_Codegen;
   Check_Proved_Elementary_Calls;
   Build_Libadalang_Tool ("dimension_check", ["dimension_check"], "PRUNT_DIMENSION_CHECK_CACHE");
   Run_Dimension_Check;
end Prebuild;
