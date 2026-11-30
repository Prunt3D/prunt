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
with Prunt.TMC_Types.TMC2240;
with Prunt.Worker_Release_Test_Support;

package Prunt.TMC2240_Test_UART is
   --  A simulated TMC2240 register file shared by every motor that uses these callbacks. Write and Read take turns on
   --  one bus, as on a board whose drivers share a UART, so a call waits while another is in progress.

   Reads : Worker_Release_Test_Support.Read_Fault;
   --  Every read passes through Reads first, so a test can stall reads or fail them as a board would. A stalled read
   --  keeps the bus until it is released.

   procedure Reset;
   --  Forget all register contents, the GSTAT flags, pending readback and capture faults, capture stops and reported
   --  errors, and let Reads succeed.

   procedure Forget (Register : TMC_Types.TMC2240.UART_Register_Address);
   --  Give Register no reply until it is next written.

   procedure Latch_Power_On_Flags;
   --  Set Reset, UV_CP, Register_Reset and VM_UVLO in GSTAT, as a TMC2240 does as it powers up. As on the driver, a
   --  GSTAT flag stays set until a 1 is written to it, and GSTAT replies with the flags that are still set rather than
   --  with the last write.

   function GSTAT_Flags return TMC_Types.TMC2240.GSTAT;
   --  Return the flags that GSTAT holds.

   procedure Drop_Next_Readback (Register : TMC_Types.TMC2240.UART_Register_Address);
   --  Report the next read of Register as missing. Writes still update the register.

   procedure Corrupt_Next_Readback (Register : TMC_Types.TMC2240.UART_Register_Address; Keep_CRC_Valid : Boolean);
   --  Give the reply to the next read of Register the unassigned register address 16#6E#, with a CRC that matches the
   --  corrupted frame if Keep_CRC_Valid and the CRC of the original frame otherwise.

   procedure Set_Supply_Voltage (Reading : TMC_Types.TMC2240.ADC_V_Supply_Volts_Type);
   --  Report Reading from ADC_VSUPPLY_AIN until the next Reset. Until then that register has no reply.

   function Was_Written (Register : TMC_Types.TMC2240.UART_Register_Address) return Boolean;
   --  Return whether Register has been written since the last Reset.

   function CHOPCONF return TMC_Types.TMC2240.CHOPCONF
   with Pre => Was_Written (TMC_Types.TMC2240.CHOPCONF_Address);
   --  Return the last value written to CHOPCONF.

   function Last_Write
     (Register : TMC_Types.TMC2240.UART_Register_Address) return TMC_Types.TMC2240.UART_Data_Message
   with Pre => Was_Written (Register);
   --  Return the last write frame stored for Register.

   procedure Write (Message : TMC_Types.TMC2240.UART_Data_Byte_Array);
   --  Store a register write frame.

   procedure Read
     (Message        : TMC_Types.TMC2240.UART_Query_Byte_Array;
      Receive_Failed : out Boolean;
      Reply          : out TMC_Types.TMC2240.UART_Data_Byte_Array);
   --  Reply with the stored register, or report a failure for an unwritten register or a dropped readback.

   procedure Start_Capture (Message : TMC_Types.TMC2240.UART_Query_Byte_Array; Steps_Per_Read : Positive);
   --  Record a capture of the register that Message reads, or, after Fail_Next_Capture_Start, raise
   --  Hardware_Communication_Error and start nothing, as a board that could not confirm the start does.

   procedure Fail_Next_Capture_Start;
   --  Make the next Start_Capture fail.

   procedure Note_Capture_Stopped;
   --  Record that the capture has stopped. The motor test hardware's stop callback calls this.

   function Capture_Stop_Count return Natural;
   --  Return how many times the capture has been stopped since the last Reset.

   function Capture_Running return Boolean;
   --  Return whether a capture has started and not stopped.

   function Last_Capture_Query return TMC_Types.TMC2240.UART_Query_Message;
   --  Return the read that the last capture repeats.

   procedure Record_Reported_Error (Occurrence : Ada.Exceptions.Exception_Occurrence);
   --  Record an error that the module reports as recoverable. Pass this as Report_Recoverable_Error.

   function Reported_Error_Count return Natural;
   --  Return how many errors have been recorded since the last Reset.

   function Last_Reported_Error_Message return String
   with Pre => Reported_Error_Count > 0;
   --  Return the message of the last recorded error.

end Prunt.TMC2240_Test_UART;
