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

package body Prunt.TMC2240_Test_UART is

   use TMC_Types.TMC2240;

   type Register_Flags is array (UART_Register_Address) of Boolean;

   Stored  : array (UART_Register_Address) of UART_Data_Byte_Array := [others => [others => 0]];
   Written : Register_Flags := [others => False];
   Dropped : Register_Flags := [others => False];

   Corrupted         : Register_Flags := [others => False];
   Corrupt_CRC_Valid : Register_Flags := [others => False];

   No_Flags : constant TMC_Types.TMC2240.GSTAT :=
     (Reset | Drv_Err | UV_CP | Register_Reset | VM_UVLO => TMC_Types.False, Reserved => 0);
   Flags    : TMC_Types.TMC2240.GSTAT := No_Flags;

   Capturing     : Boolean := False;
   Capture_Query : UART_Query_Byte_Array := [others => 0];
   Fail_Start    : Boolean := False;
   Stop_Count    : Natural := 0;

   Reported_Count : Natural := 0;
   Last_Reported  : Ada.Exceptions.Exception_Occurrence;

   protected Bus is
      entry Acquire;
      --  Wait until no other Write or Read is in progress and take the bus.

      procedure Release;
      --  Give the bus up.
   private
      Taken : Boolean := False;
   end Bus;

   protected body Bus is
      entry Acquire when not Taken is
      begin
         Taken := True;
      end Acquire;

      procedure Release is
      begin
         Taken := False;
      end Release;
   end Bus;

   procedure Start_Capture (Message : UART_Query_Byte_Array; Steps_Per_Read : Positive) is
      pragma Unreferenced (Steps_Per_Read);
   begin
      if Fail_Start then
         Fail_Start := False;
         raise Hardware_Communication_Error with "The test board did not confirm the capture start.";
      end if;

      Capturing := True;
      Capture_Query := Message;
   end Start_Capture;

   procedure Fail_Next_Capture_Start is
   begin
      Fail_Start := True;
   end Fail_Next_Capture_Start;

   procedure Note_Capture_Stopped is
   begin
      Capturing := False;
      Stop_Count := @ + 1;
   end Note_Capture_Stopped;

   function Capture_Stop_Count return Natural
   is (Stop_Count);

   function Capture_Running return Boolean
   is (Capturing);

   function Last_Capture_Query return UART_Query_Message is
      Query : UART_Query_Message;
   begin
      Query.Bytes := Capture_Query;
      return Query;
   end Last_Capture_Query;

   procedure Reset is
   begin
      Written := [others => False];
      Flags := No_Flags;
      Dropped := [others => False];
      Corrupted := [others => False];
      Fail_Start := False;
      Stop_Count := 0;
      Reported_Count := 0;
      Reads.Reset (Worker_Release_Test_Support.Succeed);
   end Reset;

   procedure Record_Reported_Error (Occurrence : Ada.Exceptions.Exception_Occurrence) is
   begin
      Ada.Exceptions.Save_Occurrence (Last_Reported, Occurrence);
      Reported_Count := @ + 1;
   end Record_Reported_Error;

   function Reported_Error_Count return Natural
   is (Reported_Count);

   function Last_Reported_Error_Message return String
   is (Ada.Exceptions.Exception_Message (Last_Reported));

   procedure Forget (Register : UART_Register_Address) is
   begin
      Written (Register) := False;
   end Forget;

   procedure Latch_Power_On_Flags is
   begin
      Flags :=
        (Reset          => TMC_Types.True,
         Drv_Err        => TMC_Types.False,
         UV_CP          => TMC_Types.True,
         Register_Reset => TMC_Types.True,
         VM_UVLO        => TMC_Types.True,
         Reserved       => 0);
   end Latch_Power_On_Flags;

   function GSTAT_Flags return TMC_Types.TMC2240.GSTAT
   is (Flags);

   procedure Drop_Next_Readback (Register : UART_Register_Address) is
   begin
      Dropped (Register) := True;
   end Drop_Next_Readback;

   procedure Corrupt_Next_Readback (Register : UART_Register_Address; Keep_CRC_Valid : Boolean) is
   begin
      Corrupted (Register) := True;
      Corrupt_CRC_Valid (Register) := Keep_CRC_Valid;
   end Corrupt_Next_Readback;

   procedure Set_Supply_Voltage (Reading : ADC_V_Supply_Volts_Type) is
      Frame : constant UART_Data_Message :=
        (Bytes_Mode => False,
         Content    =>
           (Register             => ADC_VSUPPLY_AIN_Address,
            Node                 => 0,
            CRC                  => 0,
            ADC_VSUPPLY_AIN_Data => (ADC_V_Supply => Reading, ADC_AIN => 0.0, Reserved_1 => 0, Reserved_2 => 0),
            others               => <>));
   begin
      Write (Frame.Bytes);
   end Set_Supply_Voltage;

   function Was_Written (Register : UART_Register_Address) return Boolean
   is (Written (Register));

   function CHOPCONF return TMC_Types.TMC2240.CHOPCONF is
      Frame : UART_Data_Message;
   begin
      Frame.Bytes := Stored (CHOPCONF_Address);
      return Frame.Content.CHOPCONF_Data;
   end CHOPCONF;

   function Last_Write (Register : UART_Register_Address) return UART_Data_Message is
      Frame : UART_Data_Message;
   begin
      Frame.Bytes := Stored (Register);
      return Frame;
   end Last_Write;

   procedure Write (Message : UART_Data_Byte_Array) is
      Frame : UART_Data_Message;
   begin
      Bus.Acquire;
      Frame.Bytes := Message;
      Stored (Frame.Content.Register) := Message;
      Written (Frame.Content.Register) := True;
      if Frame.Content.Register = GSTAT_Address then
         --  Writing 1 to a flag clears it.
         declare
            use type TMC_Types.TMC_Boolean;

            Cleared : constant TMC_Types.TMC2240.GSTAT := Frame.Content.GSTAT_Data;
         begin
            Flags.Reset := @ and not Cleared.Reset;
            Flags.Drv_Err := @ and not Cleared.Drv_Err;
            Flags.UV_CP := @ and not Cleared.UV_CP;
            Flags.Register_Reset := @ and not Cleared.Register_Reset;
            Flags.VM_UVLO := @ and not Cleared.VM_UVLO;
         end;
      end if;
      Bus.Release;
   end Write;

   procedure Read_On_Bus
     (Message : UART_Query_Byte_Array; Receive_Failed : out Boolean; Reply : out UART_Data_Byte_Array);
   --  Read as Read does once the bus is taken.

   procedure Read (Message : UART_Query_Byte_Array; Receive_Failed : out Boolean; Reply : out UART_Data_Byte_Array) is
   begin
      Bus.Acquire;
      begin
         Read_On_Bus (Message, Receive_Failed, Reply);
      exception
         when others =>
            Bus.Release;
            raise;
      end;
      Bus.Release;
   end Read;

   procedure Read_On_Bus
     (Message : UART_Query_Byte_Array; Receive_Failed : out Boolean; Reply : out UART_Data_Byte_Array)
   is
      Query : UART_Query_Message;
      Frame : UART_Data_Message;
   begin
      Worker_Release_Test_Support.Read (Reads);
      Query.Bytes := Message;
      declare
         Register : constant UART_Register_Address := Query.Content.Register;
      begin
         if not Written (Register) then
            Receive_Failed := True;
            Reply := [others => 0];
            return;
         end if;

         Frame.Bytes := Stored (Register);
         if Register = GSTAT_Address then
            Frame.Content.GSTAT_Data := Flags;
         end if;
         Frame.Content.Node := 255;
         Frame.Content.Is_Write := TMC_Types.False;
         Frame.Content.CRC := Compute_CRC (Frame);
         if Corrupted (Register) then
            Corrupted (Register) := False;
            --  Byte 6 holds the register address and the write flag, and byte 1 the CRC.
            Frame.Bytes (6) := 16#6E#;
            if Corrupt_CRC_Valid (Register) then
               Frame.Bytes (1) := UART_Byte (Compute_CRC (Frame));
            end if;
         end if;
         Reply := Frame.Bytes;
         Receive_Failed := Dropped (Register);
         Dropped (Register) := False;
      end;
   end Read_On_Bus;

end Prunt.TMC2240_Test_UART;
