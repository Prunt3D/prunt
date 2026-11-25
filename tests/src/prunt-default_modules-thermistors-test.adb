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

package body Prunt.Default_Modules.Thermistors.Test is

   procedure Test_Reporter_Release (T : in out Trendy_Test.Operation'Class) is
      use Prunt.Worker_Release_Test_Support;

      type Reporter_State is (Running, Failed, Stalled);
      --  Failed makes the reporter's first temperature read raise Hardware_Communication_Error, so the reporter ends
      --  before release can stop it. Stalled blocks that read until release has given up on the reporter.

      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Thermistors" => Device.Status_Schema]);
      Settings : User_Config;
      Planner  : Unused_Planner;

      function Create_Instance return My_Modules.Module_Instance_Parent'Class;

      function Create_Instance return My_Modules.Module_Instance_Parent'Class is
      begin
         return Instance : Module_Instance do
            Instance.Initialize (Settings, Status.Get_Emitter ("Thermistors"));
         end return;
      end Create_Instance;
   begin
      T.Register;
      Settings.Thermistors :=
        [others =>
           (Minimum_Temperature => 0.0 * celsius,
            Maximum_Temperature => 300.0 * celsius,
            Sensor_Model        => (Kind => Generic_3950, others => <>))];
      for State in Reporter_State loop
         declare
            Release_Failed : Boolean := False;
         begin
            Temperature_Reads.Reset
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
                       (Read_Seen (Temperature_Reads, Timeout => 30.0),
                        "the reporter must make its first temperature read");
                  end if;
               end;
            exception
               when Program_Error | Hardware_Communication_Error | Tasking_Error =>
                  Release_Failed := True;
            end;
            --  Fail the read an abandoned reporter is stalled in, which ends it.
            Temperature_Reads.Reset (Mode => Fail);
            T.Assert
              (Release_Failed = (State = Stalled),
               "release must stop a running reporter, tolerate one that has already failed, and give up on one that "
               & "has stalled");
            T.Assert
              (Worker_Was_Abandoned or else State /= Stalled,
               "giving up on a stalled reporter must stop the controller from starting another run");
         end;
      end loop;
      Temperature_Reads.Reset (Mode => Succeed);
   end Test_Reporter_Release;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'[1 => Test_Reporter_Release'Unrestricted_Access]);

end Prunt.Default_Modules.Thermistors.Test;
