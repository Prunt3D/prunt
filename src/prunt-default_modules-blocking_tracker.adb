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

with Prunt.Default_Modules.Blocking_Tracker.Status_Keys;

package body Prunt.Default_Modules.Blocking_Tracker is

   pragma Extensions_Allowed (On);

   package My_Status_Keys is new Status_Keys;

   function Create (Status_Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance'Class is
   begin
      return Result : Module_Instance do
         Result.Initialize (Status_Emitter);
      end return;
   end Create;

   procedure Publish_Blocker (Status_Emitter : Status_Manager.Status_Emitter; Value : Virtual_String);
   --  Publish Value as the blocking reason.

   procedure Publish_Blocker (Status_Emitter : Status_Manager.Status_Emitter; Value : Virtual_String) is
   begin
      Status_Emitter.Set_Value (My_Status_Keys.Blocking.Current, Value);
   end Publish_Blocker;

   protected Starts is
      procedure Register (Status_Emitter : Status_Manager.Status_Emitter; Number : out Start_Number);
      --  Record that an instance has started, publish that nothing is blocking, and return the number of its start.

      procedure Release (Status_Emitter : Status_Manager.Status_Emitter; Number : Start_Number);
      --  Publish that nothing is blocking unless an instance has started since the start numbered Number. The check
      --  and the clear are one operation, serialized with Register, so no start can come between them and publish a
      --  wait that the clear would then erase.
   private
      Count : Start_Number := 0;
   end Starts;

   protected body Starts is
      procedure Register (Status_Emitter : Status_Manager.Status_Emitter; Number : out Start_Number) is
      begin
         Count := @ + 1;
         Number := Count;
         Publish_Blocker (Status_Emitter, "");
      end Register;

      procedure Release (Status_Emitter : Status_Manager.Status_Emitter; Number : Start_Number) is
      begin
         if Count = Number then
            Publish_Blocker (Status_Emitter, "");
         end if;
      end Release;
   end Starts;

   protected body Module_Instance is
      procedure Initialize (Status_Emitter_In : Status_Manager.Status_Emitter) is
      begin
         Status_Emitter := Status_Emitter_In;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Self_Ref_In, Planner);
      begin
         Started := True;
         Starts.Register (Status_Emitter, Started_As);
      end Start;

      procedure Finalize is
      begin
         if Started then
            Started := False;
            Starts.Release (Status_Emitter, Started_As);
         end if;
      end Finalize;

      procedure Set_Blocker (Value : Virtual_String) is
      begin
         Publish_Blocker (Status_Emitter, Value);
      end Set_Blocker;

      procedure Clear_Blocker is
      begin
         Set_Blocker ("");
      end Clear_Blocker;
   end Module_Instance;

end Prunt.Default_Modules.Blocking_Tracker;
