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

with Prunt.JSON;
with Prunt.Worker_Release_Test_Support;

package body Prunt.Default_Modules.Blocking_Tracker.Registration.Test is


   Module_Name : constant Virtual_String := "Blocking Tracker";

   function Create_Instance
     (Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance_Shared_Pointers.Ref;
   --  Create an initialized but not started instance that publishes through Emitter.

   function Create_Instance
     (Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance_Shared_Pointers.Ref
   is
      function Create return My_Modules.Module_Instance_Parent'Class;

      function Create return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize (Emitter);
         end return;
      end Create;
   begin
      return Result : My_Modules.Module_Instance_Shared_Pointers.Ref do
         Result.Set (Create'Access);
      end return;
   end Create_Instance;

   function Current_Blocker (Status : Status_Manager.Status_Data_Collection) return Virtual_String
   is (Prunt.JSON.Read (Status.JSON_Data).Get (Module_Name).Get ("Blocking").Get ("Current"));
   --  Return the published blocker. A value must have been published first.

   procedure Test_Config_Check_Leaves_Live_Blocker (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Emitter : constant Status_Manager.Status_Emitter := Status.Get_Emitter (Module_Name);
      Planner : Prunt.Worker_Release_Test_Support.Unused_Planner;
      Live    : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Emitter);
   begin
      --  Sequential, as only the instance started last clears the blocker it leaves.
      T.Register (Parallelize => False);
      Module_Instance (Live.Get.Element.all).Start (Live.Weak, Planner);
      Module_Instance (Live.Get.Element.all).Set_Blocker ("Waiting for heater temperature.");

      declare
         Checker : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Emitter);
         pragma Unreferenced (Checker);
      begin
         T.Assert
           (Current_Blocker (Status) = "Waiting for heater temperature.",
            "creating an instance must not clear the blocker of the live instance");
      end;

      T.Assert
        (Current_Blocker (Status) = "Waiting for heater temperature.",
         "releasing an instance that never started must not clear the blocker of the live instance");
   end Test_Config_Check_Leaves_Live_Blocker;

   procedure Test_Retained_Instance_Leaves_Newer_Blocker (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Emitter : constant Status_Manager.Status_Emitter := Status.Get_Emitter (Module_Name);
      Planner : Prunt.Worker_Release_Test_Support.Unused_Planner;
      Newer   : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Emitter);
   begin
      --  Sequential, as an instance started by a test running alongside would count as the latest start.
      T.Register (Parallelize => False);

      declare
         Retained : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Emitter);
      begin
         --  A reference to the instance of the previous run, such as a live heater request's, outlives the start of
         --  the next run, which then publishes a wait.
         Module_Instance (Retained.Get.Element.all).Start (Retained.Weak, Planner);
         Module_Instance (Newer.Get.Element.all).Start (Newer.Weak, Planner);
         Module_Instance (Newer.Get.Element.all).Set_Blocker ("Waiting for heater temperature.");
      end;

      T.Assert
        (Current_Blocker (Status) = "Waiting for heater temperature.",
         "releasing an instance after a later one has started must not clear the later one's blocker");
   end Test_Retained_Instance_Leaves_Newer_Blocker;

   procedure Test_Racing_Release_Leaves_Newer_Blocker (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Emitter : constant Status_Manager.Status_Emitter := Status.Get_Emitter (Module_Name);
      Planner : Prunt.Worker_Release_Test_Support.Unused_Planner;
      Rounds  : constant := 200;
      Erased  : Natural := 0;
      Done    : Boolean := False
      with Atomic;
   begin
      --  Sequential, as an instance started by a test running alongside would count as the latest start.
      T.Register (Parallelize => False);

      --  A reference to the instance of the previous run, such as a live heater request's, can be released while the
      --  next run starts and publishes a wait. Each round races such a release against a start and a wait, so that a
      --  release that decides to clear before the start but clears after the wait would erase the wait.
      declare
         task Releaser is
            entry Take (Instance : in out My_Modules.Module_Instance_Shared_Pointers.Ref);
            --  Take the only reference to Instance and release it once the caller continues.

            entry Released;
            --  Wait until the instance taken last has been released.
         end Releaser;

         task Contender;
         --  Hold the status lock often, so that clears and sets queue up on it.

         task body Releaser is
         begin
            loop
               declare
                  Retained : My_Modules.Module_Instance_Shared_Pointers.Ref;
                  pragma Unreferenced (Retained);
                  --  Only held, so that leaving this block releases the instance.
               begin
                  select
                     accept Take (Instance : in out My_Modules.Module_Instance_Shared_Pointers.Ref) do
                        Retained := Instance;
                        Instance := My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
                     end Take;
                  or
                     terminate;
                  end select;
               end;
               select
                  accept Released;
               or
                  terminate;
               end select;
            end loop;
         end Releaser;

         task body Contender is
            Ignored : Virtual_String;
         begin
            while not Done loop
               Ignored := Status.JSON_Data;
            end loop;
         end Contender;
      begin
         for Round in 1 .. Rounds loop
            declare
               Older : My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Emitter);
               Newer : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Emitter);
            begin
               Module_Instance (Older.Get.Element.all).Start (Older.Weak, Planner);
               Releaser.Take (Older);
               Module_Instance (Newer.Get.Element.all).Start (Newer.Weak, Planner);
               Module_Instance (Newer.Get.Element.all).Set_Blocker ("Waiting for heater temperature.");
               Releaser.Released;

               if Current_Blocker (Status) /= "Waiting for heater temperature." then
                  Erased := @ + 1;
               end if;
            end;
         end loop;

         Done := True;
      exception
         when others =>
            Done := True;
            raise;
      end;

      T.Assert
        (Erased = 0,
         "releasing an instance while a later one starts must not clear the later one's blocker, cleared in"
         & Erased'Image
         & " of"
         & Rounds'Image
         & " rounds");
   end Test_Racing_Release_Leaves_Newer_Blocker;

   procedure Test_Start_And_Release_Clear_Blocker (T : in out Trendy_Test.Operation'Class) is
      Device  : constant Module := (My_Modules.Module with null record);
      Status  : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection ([Module_Name => Device.Status_Schema]);
      Emitter : constant Status_Manager.Status_Emitter := Status.Get_Emitter (Module_Name);
      Planner : Prunt.Worker_Release_Test_Support.Unused_Planner;
   begin
      --  Sequential, as only the instance started last clears the blocker it leaves.
      T.Register (Parallelize => False);
      Emitter.Set_Value ("Blocking", "Current", "Left by a released instance.");

      declare
         Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Emitter);
         Instance     : Module_Instance renames Module_Instance (Instance_Ref.Get.Element.all);
      begin
         Instance.Start (Instance_Ref.Weak, Planner);
         T.Assert (Current_Blocker (Status) = "", "start must publish that nothing is blocking");
         Instance.Set_Blocker ("Waiting for heater temperature.");
         T.Assert (Current_Blocker (Status) = "Waiting for heater temperature.", "set must publish the blocker");
      end;

      T.Assert (Current_Blocker (Status) = "", "releasing a started instance must clear the blocker it left");
   end Test_Start_And_Release_Clear_Blocker;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Config_Check_Leaves_Live_Blocker'Unrestricted_Access,
          Test_Retained_Instance_Leaves_Newer_Blocker'Unrestricted_Access,
          Test_Racing_Release_Leaves_Newer_Blocker'Unrestricted_Access,
          Test_Start_And_Release_Clear_Blocker'Unrestricted_Access]);

end Prunt.Default_Modules.Blocking_Tracker.Registration.Test;
