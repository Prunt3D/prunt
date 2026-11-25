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

with Prunt.Worker_Release_Test_Support;

package body Prunt.Default_Modules.Basic_Motor_Drivers.Test is

   function Create_Instance
     (Motor_Drivers_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance_Shared_Pointers.Ref;
   --  Create an initialized but not started instance that provides every motor's configuration to Motor_Drivers_Ref,
   --  from Create_Motor_Drivers_Instance.

   function Create_Instance
     (Motor_Drivers_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance_Shared_Pointers.Ref
   is
      function Create return My_Modules.Module_Instance_Parent'Class;

      function Create return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Config_In                         =>
                 (Motors => [others => (Fixed_Kind => Basic_Motor_Kind, Basic_Parameters => <>)]),
               Motor_Drivers_Module_Instance_Ref => Motor_Drivers_Ref);
         end return;
      end Create;
   begin
      return Result : My_Modules.Module_Instance_Shared_Pointers.Ref do
         Result.Set (Create'Access);
      end return;
   end Create_Instance;

   function Repeat (Item : Virtual_String) return Virtual_String;
   --  Return Item once for every motor.

   function Repeat (Item : Virtual_String) return Virtual_String is
   begin
      return Result : Virtual_String do
         for M in Motor_Name loop
            Result.Append (Item);
         end loop;
      end return;
   end Repeat;

   procedure Test_Start_Applies_Enabled_Setting (T : in out Trendy_Test.Operation'Class) is
      Planner : Prunt.Worker_Release_Test_Support.Unused_Planner;
   begin
      --  Sequential, as the tests share the power trace and the failure switch.
      T.Register (Parallelize => False);
      Fail_Power_Change := False;
      for Enabled in Boolean loop
         declare
            Motor_Drivers_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
              Create_Motor_Drivers_Instance (Enabled);
            Instance_Ref      : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
              Create_Instance (Motor_Drivers_Ref);
            Instance          : Module_Instance renames Module_Instance (Instance_Ref.Get.Element.all);
         begin
            Power_Trace := "";
            Instance.Start (Instance_Ref.Weak, Planner);
            T.Assert
              (Power_Trace = (if Enabled then Repeat ("enable;") else Repeat ("disable;")),
               "start must power up enabled motors and power down the others");
            T.Assert
              (My_Modules.Motion_Preparer'Class (Motor_Drivers_Ref.Get.Element.all).Motors_Are_Enabled
                 ([others => True]),
               "start must record the motors it powers up, so that moves and pauses see them as on");

            Power_Trace := "";
            Instance.Finalize;
            T.Assert (Power_Trace = Repeat ("disable;"), "finalize must power down every motor");
         end;
      end loop;
   end Test_Start_Applies_Enabled_Setting;

   procedure Test_Failed_Start_Still_Finalizes (T : in out Trendy_Test.Operation'Class) is
      Planner      : Prunt.Worker_Release_Test_Support.Unused_Planner;
      Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Create_Motor_Drivers_Instance (Enabled => True));
      Instance     : Module_Instance renames Module_Instance (Instance_Ref.Get.Element.all);
      Start_Failed : Boolean := False;
   begin
      --  Sequential, as the tests share the power trace and the failure switch.
      T.Register (Parallelize => False);
      Power_Trace := "";
      Fail_Power_Change := True;
      begin
         Instance.Start (Instance_Ref.Weak, Planner);
      exception
         when Hardware_Communication_Error =>
            Start_Failed := True;
      end;
      Fail_Power_Change := False;
      T.Assert (Start_Failed, "a failed power change must fail start");
      T.Assert (Power_Trace = Repeat ("enable;"), "start must still try every motor after one fails");

      Power_Trace := "";
      Instance.Finalize;
      T.Assert (Power_Trace = Repeat ("disable;"), "finalize must power down every motor after a failed start");
   end Test_Failed_Start_Still_Finalizes;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Start_Applies_Enabled_Setting'Unrestricted_Access,
          Test_Failed_Start_Still_Finalizes'Unrestricted_Access]);

end Prunt.Default_Modules.Basic_Motor_Drivers.Test;
