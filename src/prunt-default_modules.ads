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

with Prunt.Controller_Generic_Types;
with Prunt.Logger;
with Prunt.Module_Types;

pragma Warnings (Off, "unit ""Prunt.Status_Manager"" is not referenced");
--  Used by child units.
with Prunt.Status_Manager;
pragma Warnings (On, "unit ""Prunt.Status_Manager"" is not referenced");

generic
   with package My_Controller_Generic_Types is new Prunt.Controller_Generic_Types (<>);
   pragma Warnings (Off, "package ""My_Logger"" is not referenced");
   --  Used by child units.
   with package My_Logger is new Prunt.Logger;
   pragma Warnings (On, "package ""My_Logger"" is not referenced");
   pragma Warnings (Off, "formal object ""Worker_Stop_Timeout"" is not referenced");
   --  Used by child units.
   Worker_Stop_Timeout : Duration := 5.0;
   --  How long releasing a module waits for each of its background workers to accept Stop. A worker only takes longer
   --  while it is stalled in a hardware call, and release then gives up on it instead of waiting forever.
   pragma Warnings (On, "formal object ""Worker_Stop_Timeout"" is not referenced");
package Prunt.Default_Modules is
   pragma Warnings (Off, "use clause for package ""My_Controller_Generic_Types"" has no effect");
   --  Used by child units.
   use My_Controller_Generic_Types;
   pragma Warnings (On, "use clause for package ""My_Controller_Generic_Types"" has no effect");

   package My_Modules renames My_Controller_Generic_Types.My_Modules;

   subtype Planner_Interface is Module_Types.Planner_Interface;

   function Worker_Was_Abandoned return Boolean;
   --  Return True once releasing a module has given up on a stalled background worker. That worker may still return
   --  from its hardware call and carry on with the settings of the released module, so no further run may start in
   --  this process.

private

   Abandoned_Worker : Boolean := False
   with Atomic;

   function Worker_Was_Abandoned return Boolean
   is (Abandoned_Worker);

   procedure Abandon_Worker (Worker : String)
   with No_Return;
   --  Set Abandoned_Worker and raise Hardware_Communication_Error saying that Worker did not stop. Release then fails
   --  through the usual cleanup-failure path.

   Longest_Auto_Report_Interval : constant Duration := 1.0E9;
   --  About 32 years. Ada.Real_Time.Time is only as wide as Duration on the native runtime, so the clock plus an
   --  interval near Duration'Last overflows once the machine has been up for about a second. Auto-report workers
   --  schedule longer intervals with this instead, which cannot elapse in practice and keeps every deadline far
   --  inside Ada.Real_Time.Time.

   function Number_Image (Value : Dimensionless; Round_Up : Boolean := False) return String;
   --  Value to four significant digits, the last of them rounded up if Round_Up, without an exponent where that is
   --  not too long. Configuration errors use this to state limits.

end Prunt.Default_Modules;
