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

with Prunt.Config;

package body Prunt.Default_Modules.Input_Switches.Registration.Test is


   Device : constant Module := (My_Modules.Module with null record);
   Status : constant Status_Manager.Status_Data_Collection :=
     Status_Manager.Build_Collection (["Input Switches" => Device.Status_Schema]);
   --  Library-level so that it outlives an abandoned updater, which holds an emitter for it until it has ended.

   procedure Test_Updater_Release (T : in out Trendy_Test.Operation'Class) is
      use Prunt.Worker_Release_Test_Support;

      type Updater_State is (Running, Failed, Stalled);
      --  Failed makes the updater's first switch state read raise Hardware_Communication_Error, so the updater ends
      --  before release can stop it. Stalled blocks that read until release has given up on the updater.

      Settings : User_Config;
      Planner  : Unused_Planner;

      function Create_Instance return My_Modules.Module_Instance_Parent'Class;

      function Create_Instance return My_Modules.Module_Instance_Parent'Class is
      begin
         return Instance : Module_Instance do
            Instance.Initialize (Settings, Status.Get_Emitter ("Input Switches"));
         end return;
      end Create_Instance;
   begin
      T.Register;
      Settings.Switches := [others => (Enabled => True, others => <>)];
      for State in Updater_State loop
         declare
            Release_Failed : Boolean := False;
         begin
            State_Reads.Reset
              (Mode =>
                 (case State is
                    when Running => Succeed,
                    when Failed  => Fail,
                    when Stalled => Stall));
            begin
               declare
                  Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
               begin
                  Instance_Ref.Set (Create_Instance'Access);
                  Module_Instance (Instance_Ref.Get.Element.all).Start (Instance_Ref.Weak, Planner);
                  if State /= Running then
                     T.Assert
                       (Read_Seen (State_Reads, Timeout => 30.0), "the updater must make its first switch state read");
                  end if;
               end;
            exception
               when Program_Error | Hardware_Communication_Error | Tasking_Error =>
                  Release_Failed := True;
            end;
            --  Fail the read an abandoned updater is stalled in, which ends it.
            State_Reads.Reset (Mode => Fail);
            T.Assert
              (Release_Failed = (State = Stalled),
               "release must stop a running updater, tolerate one that has already failed, and give up on one that "
               & "has stalled");
            T.Assert
              (Worker_Was_Abandoned or else State /= Stalled,
               "giving up on a stalled updater must stop the controller from starting another run");
         end;
      end loop;
      State_Reads.Reset (Mode => Succeed);
   end Test_Updater_Release;

   procedure Test_Hidden_Switches (T : in out Trendy_Test.Operation'Class) is
      Schemas   : constant Config.Config_Schema_Maps.Map := ["Input Switches" => Device.Config_Schema];
      Schema    : constant Config.Config_Property_Maps.Map := My_Config_Conversions.Build_Schema;
      Tabs      : constant Config.Config_Property_Parameters_Sequence :=
        Config.Config_Property_Parameters_Sequence (Schema ("Switches"));
      File_Name : constant String := Next_Test_Filename;

      function Visible (Switch : Input_Switch_Name) return Boolean
      is (Input_Switch_Hardware (Switch).Visible_To_User);

      function Saved_Config return User_Config;
      --  Reopen the configuration file and read it back, as a restart does.

      function Saved_Config return User_Config is
         File : constant Config.Config_File := Config.Create (File_Name, Schemas);
      begin
         return My_Config_Conversions.Config_Data_To_User_Config (File.Get_Data ("Input Switches"));
      end Saved_Config;
   begin
      T.Register (Parallelize => False);

      for S in Input_Switch_Name loop
         T.Assert
           (Tabs.Children.Contains (+S'Image) = Visible (S),
            "Exactly the switches visible to the user have a configuration tab: " & S'Image);
      end loop;

      --  Settings for a hidden switch, such as a stale live configuration, are not saved.
      declare
         File : constant Config.Config_File := Config.Create (File_Name, Schemas);
         Data : Config.Config_Data := File.Get_Data ("Input Switches");
      begin
         My_Config_Conversions.User_Config_To_Config_Data
           (Data, (Switches => [others => (Enabled => True, Kind => Normally_Closed)]));
         Config.Save (Data);
      end;

      declare
         Loaded : constant User_Config := Saved_Config;
      begin
         for S in Input_Switch_Name loop
            T.Assert
              (Loaded.Switches (S).Enabled = Visible (S),
               "Saving enables a visible switch and leaves a hidden one disabled: " & S'Image);
         end loop;
      end;
   end Test_Hidden_Switches;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Updater_Release'Unrestricted_Access, Test_Hidden_Switches'Unrestricted_Access]);

   function Visibility_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'[1 => Test_Hidden_Switches'Unrestricted_Access]);

end Prunt.Default_Modules.Input_Switches.Registration.Test;
