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

with Prunt.Mockable.Faults;
with VSS.String_Vectors;

package body Prunt.Default_Modules.Config_Saving.Registration.Test is

   pragma Extensions_Allowed (On);

   use type Config.Save_Counter;

   subtype Saver_Ref is My_Modules.Module_Instance_Shared_Pointers.Ref;

   type Mock_Context
     (Logs             : not null access VSS.String_Vectors.Virtual_String_Vector;
      Fail_Preparation : Boolean)
   is new Block_End_Context with null record;
   --  A block end that keeps what is logged through it, and whose preparation for a save fails when Fail_Preparation
   --  is True.

   overriding
   function Get_Last_Command_Index (This : Mock_Context) return Command_Index
   is (0);
   overriding
   procedure Wait_For_Idle (This : Mock_Context) is null;
   overriding
   procedure Catch_Up_Planner_State (This : Mock_Context) is null;
   overriding
   procedure Prepare_Config_For_Save (This : Mock_Context);
   overriding
   procedure Log (This : Mock_Context; Message : Virtual_String);
   overriding
   procedure Log_If_Interactive (This : Mock_Context; Message : Virtual_String) is null;
   overriding
   function Cancellation_Is_Active (This : Mock_Context) return Boolean
   is (False);
   overriding
   function Extrusion_Is_Allowed (This : Mock_Context) return Boolean
   is (True);

   overriding
   procedure Prepare_Config_For_Save (This : Mock_Context) is
   begin
      if This.Fail_Preparation then
         raise Constraint_Error with "Injected preparation failure.";
      end if;
   end Prepare_Config_For_Save;

   overriding
   procedure Log (This : Mock_Context; Message : Virtual_String) is
   begin
      This.Logs.Append (Message);
   end Log;

   function Bounded_Schema (Key : Virtual_String) return Config.Versioned_Config_Schema
   is ((Version             => 1,
        Module_Instance_Tag => <>,
        Top_Level_Items     =>
          [Key =>
             Config.Config_Property_Parameters_Integer'
               (Category     => <>,
                Experimental => False,
                Present_When => Config.No_Presentation_Condition,
                Description  => "",
                Min          => 0,
                Max          => 10,
                Unit         => "",
                Default      => 0)]));
   --  Return a schema whose only setting, Key, must be in 0 .. 10. Keys are shared by every module in a file, so each
   --  module needs its own.

   procedure With_Saver
     (Action :
        not null access procedure
          (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref));
   --  Call Action with a new configuration file for modules "A" and "B", which have Bounded_Schema with the keys "a"
   --  and "b", and an instance of this module that has both registered for saving.

   procedure With_Saver
     (Action :
        not null access procedure
          (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref))
   is
      File_Name : constant String := Next_Test_Filename;
      File      : constant Config.Config_File :=
        Config.Create (File_Name, ["A" => Bounded_Schema ("a"), "B" => Bounded_Schema ("b")]);
      A         : Config.Config_Data := File.Get_Data ("A");
      B         : Config.Config_Data := File.Get_Data ("B");

      function Create_Saver return My_Modules.Module_Instance_Parent'Class;

      function Create_Saver return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance;
      end Create_Saver;

      Saver : Saver_Ref;
      --  Declared after the configuration data so that it, and the copies of the data that it holds, are finalized
      --  before the file.
   begin
      Saver.Set (Create_Saver'Access);
      Module_Instance (Saver.Get.Element.all).Register_For_Saving (A);
      Module_Instance (Saver.Get.Element.all).Register_For_Saving (B);
      Action (File_Name, File, A, B, Saver);
   end With_Saver;

   procedure Save_All (Saver : Saver_Ref; Context : Mock_Context);
   --  Run the block end of M500.

   procedure Save_All (Saver : Saver_Ref; Context : Mock_Context) is
      Event : constant Config_Save_Event := (Save_All => True, Module_Instance_Ref => Saver);
   begin
      Event.Process_After_Block (Context);
   end Save_All;

   procedure Save_One (Saver : Saver_Ref; Module_Name : Virtual_String; Context : Mock_Context);
   --  Run the block end of M500 I"Module_Name".

   procedure Save_One (Saver : Saver_Ref; Module_Name : Virtual_String; Context : Mock_Context) is
      Event : constant Config_Save_Event :=
        (Save_All => False, Module_Instance_Ref => Saver, Config_To_Save => Module_Name);
   begin
      Event.Process_After_Block (Context);
   end Save_One;

   function Only_Log_Starts_With (Logs : VSS.String_Vectors.Virtual_String_Vector; Prefix : String) return Boolean;
   --  Return whether Logs holds one message, which starts with Prefix.

   function Only_Log_Starts_With (Logs : VSS.String_Vectors.Virtual_String_Vector; Prefix : String) return Boolean is
   begin
      if Logs.Length /= 1 then
         return False;
      end if;

      declare
         Message : constant String := Conversions.To_UTF_8_String (Logs.Element (1));
      begin
         return
           Message'Length >= Prefix'Length
           and then Message (Message'First .. Message'First + Prefix'Length - 1) = Prefix;
      end;
   end Only_Log_Starts_With;

   procedure Test_Save_All_Goes_On_Past_Invalid_Module (T : in out Trendy_Test.Operation'Class);

   procedure Test_Save_All_Goes_On_Past_Invalid_Module (T : in out Trendy_Test.Operation'Class) is
      procedure Check
        (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref);

      procedure Check
        (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref)
      is
         pragma Unreferenced (File_Name);

         Logs    : aliased VSS.String_Vectors.Virtual_String_Vector;
         Context : constant Mock_Context := (Logs => Logs'Access, Fail_Preparation => False);
         Before  : constant Config.Save_Counter := File.Last_Save;
      begin
         --  "A" is saved first, and its value is outside its schema, as M207 S can make the retraction length.
         A.Set ([1 => "a"], Long_Long_Integer'(11));
         B.Set ([1 => "b"], Long_Long_Integer'(7));

         Save_All (Saver, Context);
         T.Assert (File.Last_Save = Before + 1, "M500 must still save the modules after one whose save fails");
         T.Assert
           (Only_Log_Starts_With (Logs, "The settings of module ""A"" were not saved: Config file format error"),
            "M500 must log the module whose save fails and why");

         Logs.Clear;
         A.Set ([1 => "a"], Long_Long_Integer'(4));
         Save_All (Saver, Context);
         T.Assert (File.Last_Save = Before + 2, "a failed save must keep the module's changes for a later M500");
         T.Assert (Logs.Is_Empty, "a successful M500 must log nothing");
      end Check;
   begin
      T.Register;
      With_Saver (Check'Access);
   end Test_Save_All_Goes_On_Past_Invalid_Module;

   procedure Test_Write_Failure_Is_Logged (T : in out Trendy_Test.Operation'Class);

   procedure Test_Write_Failure_Is_Logged (T : in out Trendy_Test.Operation'Class) is
      procedure Check
        (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref);

      procedure Check
        (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref)
      is
         pragma Unreferenced (A);

         Logs    : aliased VSS.String_Vectors.Virtual_String_Vector;
         Context : constant Mock_Context := (Logs => Logs'Access, Fail_Preparation => False);
         Before  : constant Config.Save_Counter := File.Last_Save;
      begin
         B.Set ([1 => "b"], Long_Long_Integer'(3));

         --  As for a full or read-only filesystem, writing the file fails.
         Mockable.Faults.Fail_After (File_Name, 0, Power_Loss => False);
         begin
            Save_One (Saver, "B", Context);
         exception
            when others =>
               Mockable.Faults.Disable_Failure;
               raise;
         end;
         Mockable.Faults.Disable_Failure;

         T.Assert (File.Last_Save = Before, "the injected failure must stop the write");
         T.Assert
           (Only_Log_Starts_With
              (Logs, "The settings of module ""B"" were not saved: Injected configuration IO interruption."),
            "M500 I must log a failed write instead of raising");

         Logs.Clear;
         Save_One (Saver, "B", Context);
         T.Assert (File.Last_Save = Before + 1, "a failed write must keep the module's changes for a later M500");
         T.Assert (Logs.Is_Empty, "a successful M500 I must log nothing");
      end Check;
   begin
      --  Injected failures are not kept apart per test.
      T.Register (Parallelize => False);
      With_Saver (Check'Access);
   end Test_Write_Failure_Is_Logged;

   procedure Test_Preparation_Failure_Saves_Nothing (T : in out Trendy_Test.Operation'Class);

   procedure Test_Preparation_Failure_Saves_Nothing (T : in out Trendy_Test.Operation'Class) is
      procedure Check
        (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref);

      procedure Check
        (File_Name : String; File : Config.Config_File; A, B : in out Config.Config_Data; Saver : Saver_Ref)
      is
         pragma Unreferenced (File_Name);

         Logs    : aliased VSS.String_Vectors.Virtual_String_Vector;
         Context : constant Mock_Context := (Logs => Logs'Access, Fail_Preparation => False);
         Failing : constant Mock_Context := (Logs => Logs'Access, Fail_Preparation => True);
         Before  : constant Config.Save_Counter := File.Last_Save;
      begin
         A.Set ([1 => "a"], Long_Long_Integer'(5));
         B.Set ([1 => "b"], Long_Long_Integer'(6));

         --  Saving after a failed preparation could store settings that a module had not brought up to date.
         Save_All (Saver, Failing);
         T.Assert (File.Last_Save = Before, "M500 must save nothing when a module can not prepare its settings");
         T.Assert
           (Only_Log_Starts_With (Logs, "The settings were not saved: Injected preparation failure."),
            "M500 must log a failed preparation instead of raising");

         Logs.Clear;
         Save_All (Saver, Context);
         T.Assert (File.Last_Save = Before + 2, "M500 must save every module once preparation succeeds");
         T.Assert (Logs.Is_Empty, "a successful M500 must log nothing");
      end Check;
   begin
      T.Register;
      With_Saver (Check'Access);
   end Test_Preparation_Failure_Saves_Nothing;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Save_All_Goes_On_Past_Invalid_Module'Unrestricted_Access,
          Test_Write_Failure_Is_Logged'Unrestricted_Access,
          Test_Preparation_Failure_Saves_Nothing'Unrestricted_Access]);

end Prunt.Default_Modules.Config_Saving.Registration.Test;
