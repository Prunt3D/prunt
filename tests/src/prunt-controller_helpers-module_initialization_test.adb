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

with Ada.Containers.Vectors;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Tags;
with Prunt.Config;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types;
with Prunt.Status_Manager;
with VSS.Strings.Conversions;

package body Prunt.Controller_Helpers.Module_Initialization_Test is

   use type Ada.Tags.Tag;

   package Tag_Vectors is new Ada.Containers.Vectors (Positive, Ada.Tags.Tag, Ada.Tags."=");

   Trace : Virtual_String;
   --  The name of every module whose initialization has started, each followed by ";".

   Log_Text : Virtual_String;
   --  Every message Initialize_Modules has logged, each followed by "|".

   generic
   package Mock_Modules is

      type Module is new My_Modules.Module with record
         Requests    : Tag_Vectors.Vector;
         --  The instance tags that Initialize requests from Get_Other_Instance, in order.
         Claimed_Tag : Ada.Tags.Tag := Ada.Tags.No_Tag;
         --  What Instance_Tag returns instead of Module_Instance'Tag, unless it is No_Tag.
      end record;

      overriding
      function Instance_Tag (This : Module) return Ada.Tags.Tag;
      --  Return Claimed_Tag, or Module_Instance'Tag when Claimed_Tag is No_Tag.

      overriding
      function Initialize
        (This                : Module;
         Config_Data         : Config.Config_Data;
         Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
         Status_Emitter      : Status_Manager.Status_Emitter;
         Get_Other_Instance  :
           access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
         return My_Modules.Module_Instance'Class;
      --  Request every tag in This.Requests, checking the tag of each returned instance, and return a Module_Instance.

      protected type Module_Instance is new My_Modules.Module_Instance with
         overriding
         procedure Start
           (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
            Planner  : Module_Types.Planner_Interface'Class);
      end Module_Instance;

      overriding
      procedure Gcode_Dispatch
        (This               : Module_Instance;
         Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Args               : in out Gcode_Arguments.Arguments;
         Planner            : Module_Types.Planner_Interface'Class;
         Command_Identifier : Module_Types.Gcode_Command_Identifier);
      --  Raise Program_Error, as mock modules have no G-code commands.

   end Mock_Modules;

   package body Mock_Modules is

      overriding
      function Instance_Tag (This : Module) return Ada.Tags.Tag
      is (if This.Claimed_Tag = Ada.Tags.No_Tag then Module_Instance'Tag else This.Claimed_Tag);

      overriding
      function Initialize
        (This                : Module;
         Config_Data         : Config.Config_Data;
         Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
         Status_Emitter      : Status_Manager.Status_Emitter;
         Get_Other_Instance  :
           access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
         return My_Modules.Module_Instance'Class
      is
         pragma Unreferenced (Config_Data, Report_Config_Error, Status_Emitter);
      begin
         for Tag of This.Requests loop
            if Get_Other_Instance (Tag).Get.Element'Tag /= Tag then
               raise Program_Error with "Get_Other_Instance returned an instance with another tag.";
            end if;
         end loop;

         return Result : Module_Instance;
      end Initialize;

      protected body Module_Instance is
         procedure Start
           (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
            Planner  : Module_Types.Planner_Interface'Class)
         is
            pragma Unreferenced (Self_Ref, Planner);
         begin
            null;
         end Start;
      end Module_Instance;

      overriding
      procedure Gcode_Dispatch
        (This               : Module_Instance;
         Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Args               : in out Gcode_Arguments.Arguments;
         Planner            : Module_Types.Planner_Interface'Class;
         Command_Identifier : Module_Types.Gcode_Command_Identifier)
      is
         pragma Unreferenced (This, Self_Ref, Args, Planner, Command_Identifier);
      begin
         raise Program_Error with "Mock modules have no G-code commands.";
      end Gcode_Dispatch;

   end Mock_Modules;

   package A_Modules is new Mock_Modules;
   package B_Modules is new Mock_Modules;
   package C_Modules is new Mock_Modules;
   package D_Modules is new Mock_Modules;

   function Initialize_Module
     (Module_Name        : Virtual_String;
      Module             : My_Modules.Module'Class;
      Get_Other_Instance :
        access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class;
   --  Add Module_Name to Trace and initialize Module without configuration or status.

   function Initialize_Module
     (Module_Name        : Virtual_String;
      Module             : My_Modules.Module'Class;
      Get_Other_Instance :
        access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      Data   : Config.Config_Data;
      Status : Status_Manager.Status_Emitter;
   begin
      Trace.Append (Module_Name);
      Trace.Append (";");
      return Module.Initialize (Data, null, Status, Get_Other_Instance);
   end Initialize_Module;

   procedure Log (Message : Virtual_String);
   --  Add Message to Log_Text.

   procedure Log (Message : Virtual_String) is
   begin
      Log_Text.Append (Message);
      Log_Text.Append ("|");
   end Log;

   function Initialize_Mock_Modules is new Initialize_Modules (Initialize_Module, Log);

   function A
     (Requests    : Tag_Vectors.Vector := [];
      Claimed_Tag : Ada.Tags.Tag := Ada.Tags.No_Tag) return My_Modules.Module'Class
   is (A_Modules.Module'(My_Modules.Module with Requests => Requests, Claimed_Tag => Claimed_Tag));
   function B (Requests : Tag_Vectors.Vector := []) return My_Modules.Module'Class
   is (B_Modules.Module'(My_Modules.Module with Requests => Requests, Claimed_Tag => Ada.Tags.No_Tag));
   function C (Requests : Tag_Vectors.Vector := []) return My_Modules.Module'Class
   is (C_Modules.Module'(My_Modules.Module with Requests => Requests, Claimed_Tag => Ada.Tags.No_Tag));
   --  Mock modules with the given requests. Each letter has its own instance tag.

   A_Tag : constant Ada.Tags.Tag := A_Modules.Module_Instance'Tag;
   B_Tag : constant Ada.Tags.Tag := B_Modules.Module_Instance'Tag;
   C_Tag : constant Ada.Tags.Tag := C_Modules.Module_Instance'Tag;
   D_Tag : constant Ada.Tags.Tag := D_Modules.Module_Instance'Tag;

   procedure Reset;
   --  Clear Trace and Log_Text.

   procedure Reset is
   begin
      Trace.Clear;
      Log_Text.Clear;
   end Reset;

   function Log_Contains (Text : String) return Boolean
   is (Ada.Strings.Fixed.Index (VSS.Strings.Conversions.To_UTF_8_String (Log_Text), Text) > 0);
   --  Return True when Text occurs in Log_Text.

   function Keys (Instances : Module_Instance_Maps.Map) return Virtual_String;
   --  Return the keys of Instances in order, each followed by ";".

   function Keys (Instances : Module_Instance_Maps.Map) return Virtual_String is
      Result : Virtual_String;
   begin
      for Cursor in Instances.Iterate loop
         Result.Append (Module_Instance_Maps.Key (Cursor));
         Result.Append (";");
      end loop;

      return Result;
   end Keys;

   procedure Expect_Program_Error
     (T : in out Trendy_Test.Operation'Class; Modules : Module_Maps.Map; Message : String);
   --  Fail with Message unless initializing Modules raises Program_Error.

   procedure Expect_Program_Error
     (T : in out Trendy_Test.Operation'Class; Modules : Module_Maps.Map; Message : String) is
   begin
      declare
         Instances : constant Module_Instance_Maps.Map :=
           Initialize_Mock_Modules (Modules, Log_Dependency_Tree => False)
         with Unreferenced;
      begin
         T.Fail (Message);
      end;
   exception
      when Error : Program_Error =>
         Log (+Ada.Exceptions.Exception_Message (Error));
   end Expect_Program_Error;

   procedure Test_Request_Initializes_Only_Requested_Module (T : in out Trendy_Test.Operation'Class);
   --  The Board 3 server's modules failed to initialize because Homing's request for Input Switches also initialized
   --  StallGuard Calibration, which requests Homing. A, B and C stand for Homing, StallGuard Calibration and Input
   --  Switches, in the order that made the old resolver fail.

   procedure Test_Request_Initializes_Only_Requested_Module (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);
      Reset;

      declare
         Instances : constant Module_Instance_Maps.Map :=
           Initialize_Mock_Modules
             (["A" => A ([C_Tag]), "B" => B ([A_Tag]), "C" => C], Log_Dependency_Tree => True);
      begin
         T.Assert (Trace = "A;C;B;", "a request must initialize only the requested module, before the next module");
         T.Assert (Keys (Instances) = "C;A;B;", "each instance must follow the instances that its module requested");
         T.Assert
           (Log_Text = "Module dependency tree:|- B|  - A|    - C|",
            "the dependency tree must show the requests: " & VSS.Strings.Conversions.To_UTF_8_String (Log_Text));
      end;
   end Test_Request_Initializes_Only_Requested_Module;

   procedure Test_Dependency_Loop (T : in out Trendy_Test.Operation'Class);
   --  A requests B, B requests C and C requests B, so the loop does not include A.

   procedure Test_Dependency_Loop (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);
      Reset;

      Expect_Program_Error
        (T, ["A" => A ([B_Tag]), "B" => B ([C_Tag]), "C" => C ([B_Tag])], "a dependency loop must be rejected");
      T.Assert (Trace = "A;B;C;", "the modules must be initialized along the requests until the loop closes");
      T.Assert
        (Log_Contains ("Module dependency loop: B -> C -> B."),
         "the log must name the loop alone: " & VSS.Strings.Conversions.To_UTF_8_String (Log_Text));
   end Test_Dependency_Loop;

   procedure Test_Missing_Module (T : in out Trendy_Test.Operation'Class);
   --  A requests the instance tag of a module that is not in the module set.

   procedure Test_Missing_Module (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);
      Reset;

      Expect_Program_Error (T, ["A" => A ([D_Tag]), "B" => B], "a request for a missing module must be rejected");
      T.Assert (Trace = "A;", "no other module may be initialized to look for the requested one");
      T.Assert
        (Log_Contains (" requested by A. No active module has this instance tag."),
         "the log must say that no module has the tag: " & VSS.Strings.Conversions.To_UTF_8_String (Log_Text));
   end Test_Missing_Module;

   procedure Test_Instance_Tag_Checks (T : in out Trendy_Test.Operation'Class);
   --  Two modules may not declare the same instance tag, and a module's instances must have the tag it declares.

   procedure Test_Instance_Tag_Checks (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register (Parallelize => False);
      Reset;

      Expect_Program_Error (T, ["A" => A, "Other A" => A, "B" => B], "duplicate instance tags must be rejected");
      T.Assert (Trace.Is_Empty, "duplicate instance tags must be rejected before any module is initialized");
      T.Assert
        (Log_Contains ("Duplicate module tag: ") and then Log_Contains ("Other A"),
         "the error must name both modules: " & VSS.Strings.Conversions.To_UTF_8_String (Log_Text));

      Reset;
      Expect_Program_Error
        (T, ["A" => A (Claimed_Tag => D_Tag)], "an instance must have its module's Instance_Tag");
      T.Assert (Trace = "A;", "the instance tag can only be checked after initialization");
      T.Assert
        (Log_Contains ("Module A returned an instance of "),
         "the error must name the module: " & VSS.Strings.Conversions.To_UTF_8_String (Log_Text));
   end Test_Instance_Tag_Checks;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Request_Initializes_Only_Requested_Module'Unrestricted_Access,
          Test_Dependency_Loop'Unrestricted_Access,
          Test_Missing_Module'Unrestricted_Access,
          Test_Instance_Tag_Checks'Unrestricted_Access]);

end Prunt.Controller_Helpers.Module_Initialization_Test;
