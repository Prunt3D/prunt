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

package body Prunt.Worker_Release_Test_Support is

   protected body Read_Fault is
      procedure Reset (Mode : Read_Mode) is
      begin
         if Mode /= Stall then
            Released (Mode) := @ + Pending_Stalls;
            Pending_Stalls := 0;
         end if;
         Current_Mode := Mode;
         Read_Count := 0;
      end Reset;

      procedure Record_Read (Mode : out Read_Mode) is
      begin
         if Read_Count < Natural'Last then
            Read_Count := @ + 1;
         end if;
         Mode := Current_Mode;
         if Mode = Stall then
            Pending_Stalls := @ + 1;
         end if;
      end Record_Read;

      entry Wait_Until_Not_Stalled (Mode : out Read_Mode) when Released (Succeed) > 0 or else Released (Fail) > 0 is
      begin
         --  Each Read_Fault has one reader at a time, so there is only one released read to choose from.
         Mode := (if Released (Fail) > 0 then Fail else Succeed);
         Released (Mode) := @ - 1;
      end Wait_Until_Not_Stalled;

      entry Wait_For_Read when Read_Count > 0 is
      begin
         null;
      end Wait_For_Read;
   end Read_Fault;

   procedure Read (Fault : in out Read_Fault) is
      Mode : Read_Mode;
   begin
      Fault.Record_Read (Mode);
      if Mode = Stall then
         Fault.Wait_Until_Not_Stalled (Mode);
      end if;
      if Mode = Fail then
         raise Hardware_Communication_Error with "Simulated hardware read failure.";
      end if;
   end Read;

   function Read_Seen (Fault : in out Read_Fault; Timeout : Duration) return Boolean is
   begin
      select
         Fault.Wait_For_Read;
         return True;
      or
         delay Timeout;
         return False;
      end select;
   end Read_Seen;

   package body Flush_Recording is
      overriding
      procedure Flush
        (This        : Recording_Planner;
         Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
         Live_Scales : Boolean := True) is
      begin
         This.Flushed.Replace_Element (Extra_Data);
      end Flush;
   end Flush_Recording;

end Prunt.Worker_Release_Test_Support;
