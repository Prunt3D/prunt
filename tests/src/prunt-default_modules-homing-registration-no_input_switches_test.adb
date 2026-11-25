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

with Ada.Exceptions;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.Homing.Registration.No_Input_Switches_Test is


   procedure Test_Initialize_Without_Input_Switches (T : in out Trendy_Test.Operation'Class);

   procedure Test_Initialize_Without_Input_Switches (T : in out Trendy_Test.Operation'Class) is
      use type Ada.Tags.Tag;

      package Motor_Drivers_Module renames Kinematics_Module.Motor_Drivers_Module;
      package Basic_Motor_Drivers_Module renames Kinematics_Module.Basic_Motor_Drivers_Module;

      Config_Saving_Device       : constant Config_Saving_Registration.Module := (My_Modules.Module with null record);
      Motor_Drivers_Device       : constant Motor_Drivers_Registration.Module := (My_Modules.Module with null record);
      Basic_Motor_Drivers_Device : constant Basic_Motor_Drivers_Registration.Module :=
        (My_Modules.Module with null record);
      Kinematics_Device          : constant Kinematics_Registration.Module := (My_Modules.Module with null record);
      Homing_Device              : constant Module := (My_Modules.Module with null record);
      File                       : constant Config.Config_File :=
        Config.Create
          (Next_Test_Filename,
           ["Config Saving"       => Config_Saving_Device.Config_Schema,
            "Motor Drivers"       => Motor_Drivers_Device.Config_Schema,
            "Basic Motor Drivers" => Basic_Motor_Drivers_Device.Config_Schema,
            "Kinematics"          => Kinematics_Device.Config_Schema,
            "Homing"              => Homing_Device.Config_Schema]);
      Homing_Data                : Config.Config_Data := File.Get_Data ("Homing");
      Homing_Config              : User_Config := (others => <>);
      Status                     : Status_Manager.Status_Emitter;
      Config_Saving_Ref          : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Motor_Drivers_Ref          : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Basic_Motor_Drivers_Ref    : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Kinematics_Ref             : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Homing_Ref                 : My_Modules.Module_Instance_Shared_Pointers.Ref;

      procedure Report_Config_Error (Path : Config.Config_Path; Message : Virtual_String);

      procedure Report_Config_Error (Path : Config.Config_Path; Message : Virtual_String) is
         pragma Unreferenced (Path);
      begin
         T.Fail ("Unexpected configuration error: " & VSS.Strings.Conversions.To_UTF_8_String (Message));
      end Report_Config_Error;

      function Get_Other_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref;
      --  Return the instance of an active module, as the controller does. Hardware without input switches or TMC2240
      --  motors has neither an Input Switches nor a TMC2240 Drivers module, so asking for either fails as it does in
      --  the controller.

      function Get_Other_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref is
      begin
         if Tag = Config_Saving_Module.Module_Instance'Tag then
            return Config_Saving_Ref;
         elsif Tag = Motor_Drivers_Module.Module_Instance'Tag then
            return Motor_Drivers_Ref;
         elsif Tag = Basic_Motor_Drivers_Module.Module_Instance'Tag then
            return Basic_Motor_Drivers_Ref;
         elsif Tag = Kinematics_Module.Module_Instance'Tag then
            return Kinematics_Ref;
         else
            raise Program_Error with "No active module has tag " & Ada.Tags.Expanded_Name (Tag);
         end if;
      end Get_Other_Instance;

      function Initialize_Config_Saving return My_Modules.Module_Instance_Parent'Class
      is (Config_Saving_Device.Initialize
            (File.Get_Data ("Config Saving"), Report_Config_Error'Access, Status, Get_Other_Instance'Access));

      function Initialize_Motor_Drivers return My_Modules.Module_Instance_Parent'Class
      is (Motor_Drivers_Device.Initialize
            (File.Get_Data ("Motor Drivers"), Report_Config_Error'Access, Status, Get_Other_Instance'Access));

      function Initialize_Basic_Motor_Drivers return My_Modules.Module_Instance_Parent'Class
      is (Basic_Motor_Drivers_Device.Initialize
            (File.Get_Data ("Basic Motor Drivers"), Report_Config_Error'Access, Status, Get_Other_Instance'Access));

      function Initialize_Kinematics return My_Modules.Module_Instance_Parent'Class
      is (Kinematics_Device.Initialize
            (File.Get_Data ("Kinematics"), Report_Config_Error'Access, Status, Get_Other_Instance'Access));

      function Initialize_Homing return My_Modules.Module_Instance_Parent'Class
      is (Homing_Device.Initialize (Homing_Data, Report_Config_Error'Access, Status, Get_Other_Instance'Access));
   begin
      T.Register (Parallelize => False);

      T.Assert
        (Input_Switches_Module.Input_Switch_Hardware'Length = 0
         and then
           (for all Motor in Motor_Name => TMC2240_Drivers_Module.Motor_Hardware (Motor).Kind /= TMC2240_UART_Kind),
         "The test hardware has no input switches and no TMC2240 motors");

      --  Without switches or StallGuard, every axis is homed by setting its position.
      for Axis in X_Axis .. Z_Axis loop
         Homing_Config.Homing.Axes (Axis).Homing_Method := (Kind => Set_To_Value, Set_To_Value => (others => <>));
      end loop;
      pragma Warnings (Off, "*modified by call, but value might not be referenced");
      My_Config_Conversions.User_Config_To_Config_Data (Homing_Data, Homing_Config);
      pragma Warnings (On, "*modified by call, but value might not be referenced");

      Config_Saving_Ref.Set (Initialize_Config_Saving'Access);
      Motor_Drivers_Ref.Set (Initialize_Motor_Drivers'Access);
      Basic_Motor_Drivers_Ref.Set (Initialize_Basic_Motor_Drivers'Access);
      Kinematics_Ref.Set (Initialize_Kinematics'Access);

      begin
         Homing_Ref.Set (Initialize_Homing'Access);
      exception
         when E : Program_Error =>
            T.Fail ("Homing failed to initialize: " & Ada.Exceptions.Exception_Message (E));
      end;

      T.Assert (not Homing_Ref.Is_Null, "Homing initializes without an Input Switches module");
   end Test_Initialize_Without_Input_Switches;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'[Test_Initialize_Without_Input_Switches'Unrestricted_Access]);

end Prunt.Default_Modules.Homing.Registration.No_Input_Switches_Test;
