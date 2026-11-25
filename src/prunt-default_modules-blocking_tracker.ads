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

with Prunt.Module_Types; use Prunt.Module_Types;
with Prunt.Status_Manager;

generic
package Prunt.Default_Modules.Blocking_Tracker is

   type Module_Instance_Interface is synchronized interface;

   procedure Set_Blocker (This : in out Module_Instance_Interface; Value : Virtual_String) is abstract;
   --  Set the blocking reason.

   procedure Clear_Blocker (This : in out Module_Instance_Interface) is abstract;
   --  Clear the blocking reason.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Module_Instance_Interface with private
   with Annotate => (Prunt_Config, Module_Instance);

private

   function Create (Status_Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance that keeps Status_Emitter without publishing.

   type Status_Blocking is record
      Current : Virtual_String;
      --  Current blocking wait, if any.
   end record;

   type Module_Status is record
      Blocking : Status_Blocking;
   end record
   with Annotate => (Prunt_Config, Root_Status);

   type Start_Number is mod 2**64;
   --  Numbers the starts of this package's instances, which all publish the same blocker.

   protected type Module_Instance is new My_Modules.Module_Instance and Module_Instance_Interface with
      procedure Initialize (Status_Emitter_In : Status_Manager.Status_Emitter);
      --  Keep the emitter without publishing, as an instance created only to check a config must not change the
      --  status.

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);
      --  Publish that nothing is blocking.

      overriding
      procedure Finalize;
      --  Clear the blocker of a started instance, so that a wait it never cleared, for example one that raised, does
      --  not outlive it when the next instance fails to start. Once a later instance has started the blocker is its
      --  own, so it is left alone: a reference kept past teardown, such as a live heater request's, can release this
      --  instance while the next run starts or after it has published a wait. The check and the clear are serialized
      --  with later starts, so a release that races a start can not erase a wait published after that start.

      overriding
      procedure Set_Blocker (Value : Virtual_String);

      overriding
      procedure Clear_Blocker;
   private
      Status_Emitter : Status_Manager.Status_Emitter;
      Started        : Boolean := False;
      Started_As     : Start_Number := 0;
   end Module_Instance;

end Prunt.Default_Modules.Blocking_Tracker;
