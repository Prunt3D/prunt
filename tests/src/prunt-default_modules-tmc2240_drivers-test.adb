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
with Ada.Real_Time;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Prunt.TMC2240_Test_UART;
with Prunt.Worker_Release_Test_Support;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.TMC2240_Drivers.Test is

   procedure Ignore_Config_Error (Path : Prunt.Config.Config_Path; Message : Virtual_String) is null;

   procedure Test_Excessive_Hysteresis_Reports_Config_Error (T : in out Trendy_Test.Operation'Class) is
      use Ada.Strings.Unbounded;

      Realistic_Motor : constant User_Config_SpreadCycle_Derived :=
        (Input_Voltage => 24.0 * volt, Phase_Inductance => 1.25 * millihenry, Phase_Resistance => 1.2 * ohm);
      --  Optimize_Spreadcycle gives this motor a hysteresis sum of 20 at 1.5 A and IRUN 1.0, and 19 at IRUN 0.97.

      Full_Scale_Only_Motor : constant User_Config_SpreadCycle_Derived :=
        (Input_Voltage => 24.0 * volt, Phase_Inductance => 1.88 * millihenry, Phase_Resistance => 2.0 * ohm);
      --  With Blank_24 at 1 A this motor's hysteresis sum is 15 at IRUN 1.0, which is one above the full-scale limit,
      --  and 14 at IRUN 0.97.

      procedure Check (Name : String; Config : User_Config_TMC2240; Expected_Error : String);
      --  Expected_Error is a fragment of the hysteresis error, or empty if no error may be reported.

      procedure Check (Name : String; Config : User_Config_TMC2240; Expected_Error : String) is
         Errors : Unbounded_String;

         procedure Record_Config_Error (Path : Prunt.Config.Config_Path; Message : Virtual_String) is
            pragma Unreferenced (Path);
         begin
            Append (Errors, VSS.Strings.Conversions.To_UTF_8_String (Message) & ASCII.LF);
         end Record_Config_Error;
      begin
         declare
            Registers : constant TMC2240_Registers :=
              Generate_Default_Registers
                (Config              => Config,
                 Motor_Enabled       => True,
                 Report_Config_Error => Record_Config_Error'Access,
                 Motor               => Motor_Name'First,
                 Distance_Per_Step   => 0.01 * mm);
            pragma Unreferenced (Registers);
         begin
            null;
         end;

         if Expected_Error = "" then
            T.Assert (Errors = "", Name & ": no error expected, got: " & To_String (Errors));
         else
            T.Assert
              (Ada.Strings.Fixed.Index (To_String (Errors), Expected_Error) /= 0,
               Name & ": expected an error containing '" & Expected_Error & "', got: " & To_String (Errors));
         end if;
      exception
         when E : Constraint_Error =>
            T.Fail (Name & ": the reported config error must not be followed by an exception: "
                    & Ada.Exceptions.Exception_Message (E));
      end Check;
   begin
      T.Register;

      Check
        ("default Derived parameters",
         (IRUN => 1.0, others => <>),
         "Automatically computed hysteresis sum is too high. Check that motor parameters are correct. If parameters "
         & "are correct then decrease TBL, decrease IRUN, or use manual tuning." & ASCII.LF);
      Check
        ("realistic Derived motor at full scale",
         (Run_Current => 1.5 * amp,
          IRUN        => 1.0,
          CHM         => (Kind => SpreadCycle, SpreadCycle => (Kind => Derived, Derived => Realistic_Motor)),
          others      => <>),
         "A very small reduction of IRUN and IRUN During Homing to 0.97");
      --  Following that advice for IRUN alone leaves IRUN During Homing above it, which is rejected.
      Check
        ("realistic Derived motor with only IRUN reduced",
         (Run_Current => 1.5 * amp,
          IRUN        => 0.97,
          CHM         => (Kind => SpreadCycle, SpreadCycle => (Kind => Derived, Derived => Realistic_Motor)),
          others      => <>),
         "IRUN during homing must be less than or equal to IRUN.");
      Check
        ("realistic Derived motor below full scale",
         (Run_Current        => 1.5 * amp,
          IRUN               => 0.97,
          IRUN_During_Homing => 0.97,
          CHM                => (Kind => SpreadCycle, SpreadCycle => (Kind => Derived, Derived => Realistic_Motor)),
          others             => <>),
         "");
      Check
        ("Derived motor just above the full-scale limit",
         (Run_Current => 1.0 * amp,
          IRUN        => 1.0,
          TBL         => Blank_24,
          CHM         => (Kind => SpreadCycle, SpreadCycle => (Kind => Derived, Derived => Full_Scale_Only_Motor)),
          others      => <>),
         "A very small reduction of IRUN and IRUN During Homing to 0.97");
      Check
        ("Derived motor just above the full-scale limit, below full scale",
         (Run_Current        => 1.0 * amp,
          IRUN               => 0.97,
          IRUN_During_Homing => 0.97,
          TBL                => Blank_24,
          CHM                =>
            (Kind => SpreadCycle, SpreadCycle => (Kind => Derived, Derived => Full_Scale_Only_Motor)),
          others             => <>),
         "");
      Check
        ("Manual HSTRT + HEND above 14",
         (IRUN   => 1.0,
          CHM    =>
            (Kind => SpreadCycle, SpreadCycle => (Kind => Manual, Manual => (HSTRT => 8, HEND => 12))),
          others => <>),
         "HSTRT + HEND must be less than 15");
   end Test_Excessive_Hysteresis_Reports_Config_Error;

   procedure Test_Constant_Off_Time_Offset_Range (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      --  The 4-bit HEND_OFFSET field holds OFFSET + 3, so every resultant value from -3 to 12 must be accepted.
      for Offset in User_Config_Integer range -3 .. 12 loop
         declare
            Registers : constant TMC2240_Registers :=
              Generate_Default_Registers
                (Config              =>
                   (CHM    =>
                      (Kind              => Constant_Off_Time,
                       Constant_Off_Time => (OFFSET => Offset, others => <>)),
                    others => <>),
                 Motor_Enabled       => True,
                 Report_Config_Error => Ignore_Config_Error'Access,
                 Motor               => Motor_Name'First,
                 Distance_Per_Step   => 0.01 * mm);
         begin
            T.Assert
              (User_Config_Integer (Registers.CHOPCONF.HEND_OFFSET) = Offset + 3,
               "OFFSET" & Offset'Image & " gives HEND_OFFSET" & Registers.CHOPCONF.HEND_OFFSET'Image);
         end;
      end loop;
   end Test_Constant_Off_Time_Offset_Range;

   procedure Test_Derived_Hysteresis_Decodes_IRUN (T : in out Trendy_Test.Operation'Class) is
      procedure Check
        (Name                : String;
         TBL                 : TBL_Type;
         TOFF                : TOFF_Type;
         Motor_Inductance    : Inductance;
         Motor_Resistance    : Resistance;
         Motor_Peak_Current  : Current;
         IRUN                : TMC_Types.Unsigned_5;
         Expected_HSTRT      : TMC_Types.Unsigned_3;
         Expected_HEND       : TMC_Types.Unsigned_4;
         Expected_Full_Scale : Boolean);
      --  Expected_HSTRT and Expected_HEND are register values, so HSTRT - 1 and HEND + 3.

      procedure Check
        (Name                : String;
         TBL                 : TBL_Type;
         TOFF                : TOFF_Type;
         Motor_Inductance    : Inductance;
         Motor_Resistance    : Resistance;
         Motor_Peak_Current  : Current;
         IRUN                : TMC_Types.Unsigned_5;
         Expected_HSTRT      : TMC_Types.Unsigned_3;
         Expected_HEND       : TMC_Types.Unsigned_4;
         Expected_Full_Scale : Boolean)
      is
         HSTRT                       : TMC_Types.Unsigned_3;
         HEND                        : TMC_Types.Unsigned_4;
         Sum_Too_High                : Boolean;
         Sum_Too_High_For_Full_Scale : Boolean;
         Excessive_Heating           : Boolean;
         Driver_Voltage_Too_Low      : Boolean;
         pragma Unreferenced (Excessive_Heating, Driver_Voltage_Too_Low);
         --  These only depend on Driver_Voltage, Motor_Resistance and Motor_Peak_Current, not on IRUN.
      begin
         Optimize_Spreadcycle
           (Driver_Voltage              => 24.0 * volt,
            TBL                         => TBL,
            Motor_Inductance            => Motor_Inductance,
            Motor_Resistance            => Motor_Resistance,
            Motor_Peak_Current          => Motor_Peak_Current,
            TOFF                        => TOFF,
            IRUN                        => IRUN,
            HSTRT                       => HSTRT,
            HEND                        => HEND,
            Sum_Too_High                => Sum_Too_High,
            Sum_Too_High_For_Full_Scale => Sum_Too_High_For_Full_Scale,
            Excessive_Heating           => Excessive_Heating,
            Driver_Voltage_Too_Low      => Driver_Voltage_Too_Low);

         T.Assert
           (HSTRT = Expected_HSTRT and then HEND = Expected_HEND,
            Name & ": expected HSTRT" & Expected_HSTRT'Image & " and HEND" & Expected_HEND'Image & ", got HSTRT"
            & HSTRT'Image & " and HEND" & HEND'Image);
         T.Assert
           (Sum_Too_High_For_Full_Scale = Expected_Full_Scale,
            Name & ": Sum_Too_High_For_Full_Scale should be " & Expected_Full_Scale'Image);
         T.Assert (not Sum_Too_High, Name & ": Sum_Too_High should be False");
      end Check;
   begin
      T.Register;

      --  IRUN register 31 is full-scale current. Scaling by 31/32 instead gives sums of 14 and 10 here.
      Check
        ("sum of 15 at register 31",
         TBL                 => Blank_24,
         TOFF                => Off_120,
         Motor_Inductance    => 1.88 * millihenry,
         Motor_Resistance    => 2.0 * ohm,
         Motor_Peak_Current  => 1.0 * amp,
         IRUN                => 31,
         Expected_HSTRT      => 7,
         Expected_HEND       => 10,
         Expected_Full_Scale => True);
      Check
        ("sum of 11 at register 31",
         TBL                 => Blank_36,
         TOFF                => Off_120,
         Motor_Inductance    => 1.5 * millihenry,
         Motor_Resistance    => 1.1 * ohm,
         Motor_Peak_Current  => 2.0 * amp,
         IRUN                => 31,
         Expected_HSTRT      => 7,
         Expected_HEND       => 6,
         Expected_Full_Scale => False);
      --  IRUN register 0 is 1/32 of full-scale current, not zero, which would always give the minimum sum of -2. This
      --  motor is not realistic: it only makes the drop large enough to be visible at 1/32.
      Check
        ("sum of 12 at register 0",
         TBL                 => Blank_54,
         TOFF                => Off_248,
         Motor_Inductance    => 0.2 * millihenry,
         Motor_Resistance    => 1.0 * ohm,
         Motor_Peak_Current  => 0.5 * amp,
         IRUN                => 0,
         Expected_HSTRT      => 7,
         Expected_HEND       => 7,
         Expected_Full_Scale => False);
   end Test_Derived_Hysteresis_Decodes_IRUN;

   procedure Test_Disable_After_Manager_Termination (T : in out Trendy_Test.Operation'Class) is
      Motor              : constant Motor_Name := Motor_Name'First;
      Disabled_In_Config : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => False,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Enabled_In_Config  : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Emitter            : Status_Manager.Status_Emitter;
      Enable_Failed      : Boolean := False;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;
      T.Assert (Enabled_In_Config.CHOPCONF.TOFF /= Disable_Driver, "the default configuration enables the driver");

      begin
         declare
            Manager : TMC_Motor_Manager;
         begin
            Manager.Kind := TMC2240_UART_Kind;
            Manager.Motor := Motor;
            Manager.UART.Set (Create_UART_Manager'Access);
            Manager.CHOPCONF := Disabled_In_Config.CHOPCONF;
            Manager.Started := True;
            Manager.UART.Get.Setup (Disabled_In_Config, Motor, Emitter);

            --  Enabling a motor that the configuration disables is a programming error, which escapes the Enable entry
            --  body and terminates the manager.
            begin
               Manager.UART.Get.Enable;
            exception
               when Constraint_Error =>
                  Enable_Failed := True;
            end;

            T.Assert (Enable_Failed, "enabling a motor disabled in config fails");
            declare
               use type Ada.Real_Time.Time;
               Deadline : constant Ada.Real_Time.Time := Ada.Real_Time.Clock + Ada.Real_Time.Seconds (30);
            begin
               while not Manager.UART.Get.Element.all'Terminated and then Ada.Real_Time.Clock < Deadline loop
                  delay 0.001;
               end loop;
            end;
            T.Assert (Manager.UART.Get.Element.all'Terminated, "the failed Enable terminates the manager");

            --  Leave the driver enabled, as an earlier configuration might have, so that only cleanup can disable it.
            Write_And_Validate
              ((Bytes_Mode => False,
                Content    =>
                  (Register => CHOPCONF_Address, CHOPCONF_Data => Enabled_In_Config.CHOPCONF, others => <>)),
               Motor);
         end;
      exception
         when E : Program_Error =>
            --  An exception propagated by Finalize is re-raised as Program_Error after leaving the block.
            T.Fail
              ("stopping a terminated manager must not fail cleanup: " & Ada.Exceptions.Exception_Information (E));
      end;

      T.Assert
        (TMC2240_Test_UART.CHOPCONF.TOFF = Disable_Driver, "cleanup disables the driver after the manager terminates");
   end Test_Disable_After_Manager_Termination;

   procedure Test_UART_Failures_Are_Recoverable (T : in out Trendy_Test.Operation'Class) is
      Motor     : constant Motor_Name := Motor_Name'First;
      Registers : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Emitter   : Status_Manager.Status_Emitter;

      type Failing_Entry is (Setup_Entry, Enable_Entry, Disable_Entry);

      procedure Check (Failing : Failing_Entry);
      --  Lose the CHOPCONF readback of the write that Failing makes and check that the error is reported as
      --  recoverable, that the manager survives it, and that cleanup still disables the driver.

      procedure Check (Failing : Failing_Entry) is
         Name : constant String := Failing'Image;
      begin
         TMC2240_Test_UART.Reset;

         begin
            declare
               Manager : TMC_Motor_Manager;
            begin
               Manager.Kind := TMC2240_UART_Kind;
               Manager.Motor := Motor;
               Manager.UART.Set (Create_UART_Manager'Access);
               Manager.CHOPCONF := Registers.CHOPCONF;
               Manager.Started := True;
               if Failing /= Setup_Entry then
                  Manager.UART.Get.Setup (Registers, Motor, Emitter);
               end if;

               TMC2240_Test_UART.Drop_Next_Readback (CHOPCONF_Address);
               begin
                  case Failing is
                     when Setup_Entry   =>
                        Manager.UART.Get.Setup (Registers, Motor, Emitter);

                     when Enable_Entry  =>
                        Manager.UART.Get.Enable;

                     when Disable_Entry =>
                        Manager.UART.Get.Disable;
                  end case;
                  T.Fail (Name & ": a missing CHOPCONF readback must fail the call");
               exception
                  when Hardware_Communication_Error =>
                     null;
                  when E : TMC_UART_Error | Tasking_Error =>
                     T.Fail
                       (Name
                        & ": the caller must get Hardware_Communication_Error, got "
                        & Ada.Exceptions.Exception_Name (E));
               end;

               T.Assert
                 (TMC2240_Test_UART.Reported_Error_Count = 1,
                  Name & ": the failure is reported once, got" & TMC2240_Test_UART.Reported_Error_Count'Image);
               T.Assert
                 (Ada.Strings.Fixed.Index
                    (TMC2240_Test_UART.Last_Reported_Error_Message, "No response from motor driver")
                  /= 0,
                  Name & ": the report keeps the UART error: " & TMC2240_Test_UART.Last_Reported_Error_Message);

               --  The manager survives the failure but rejects further operations without reporting them again.
               begin
                  Manager.UART.Get.Disable;
                  T.Fail (Name & ": the manager must reject operations after a failure");
               exception
                  when Hardware_Communication_Error =>
                     null;
                  when Tasking_Error =>
                     T.Fail (Name & ": the failure terminated the manager");
               end;
               T.Assert
                 (TMC2240_Test_UART.Reported_Error_Count = 1,
                  Name & ": a rejected operation does not report the failure again");
            end;
         exception
            when E : Program_Error =>
               T.Fail (Name & ": cleanup must not fail: " & Ada.Exceptions.Exception_Information (E));
         end;

         T.Assert (TMC2240_Test_UART.CHOPCONF.TOFF = Disable_Driver, Name & ": cleanup disables the driver");
      end Check;
   begin
      T.Register (Parallelize => False);

      for Failing in Failing_Entry loop
         Check (Failing);
      end loop;
   end Test_UART_Failures_Are_Recoverable;

   procedure Test_Disable_Without_Readback (T : in out Trendy_Test.Operation'Class) is
      Motor          : constant Motor_Name := Motor_Name'First;
      Registers      : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Emitter        : Status_Manager.Status_Emitter;
      Cleanup_Failed : Boolean := False;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;

      begin
         declare
            Manager : TMC_Motor_Manager;
         begin
            Manager.Kind := TMC2240_UART_Kind;
            Manager.Motor := Motor;
            Manager.UART.Set (Create_UART_Manager'Access);
            Manager.CHOPCONF := Registers.CHOPCONF;
            Manager.Started := True;
            Manager.UART.Get.Setup (Registers, Motor, Emitter);
            T.Assert (TMC2240_Test_UART.CHOPCONF.TOFF /= Disable_Driver, "setup enables the driver");

            --  The driver still receives writes, but the next CHOPCONF reply is lost.
            TMC2240_Test_UART.Drop_Next_Readback (CHOPCONF_Address);
         end;
      exception
         when Program_Error =>
            --  Finalize reports the unconfirmed disable, which is re-raised as Program_Error after leaving the block.
            Cleanup_Failed := True;
      end;

      T.Assert (Cleanup_Failed, "cleanup reports a disable that the driver did not confirm");
      T.Assert
        (TMC2240_Test_UART.CHOPCONF.TOFF = Disable_Driver, "cleanup sends the disable even when replies are lost");
   end Test_Disable_Without_Readback;

   procedure Test_Setup_Clears_Power_On_Flags (T : in out Trendy_Test.Operation'Class) is
      Motor     : constant Motor_Name := Motor_Name'First;
      Registers : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Emitter   : Status_Manager.Status_Emitter;
      Flags     : TMC_Types.TMC2240.GSTAT;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;
      TMC2240_Test_UART.Latch_Power_On_Flags;

      declare
         Manager : TMC_Motor_Manager;
      begin
         Manager.Kind := TMC2240_UART_Kind;
         Manager.Motor := Motor;
         Manager.UART.Set (Create_UART_Manager'Access);
         Manager.CHOPCONF := Registers.CHOPCONF;
         Manager.Started := True;
         Manager.UART.Get.Setup (Registers, Motor, Emitter);
         Flags := TMC2240_Test_UART.GSTAT_Flags;
      end;

      T.Assert (TMC2240_Test_UART.Reported_Error_Count = 0, "setup reports no UART failure");
      T.Assert (Flags.Reset = TMC_Types.False, "setup clears the power-on reset flag");
      T.Assert (Flags.Register_Reset = TMC_Types.False, "setup clears the power-on register reset flag");
      T.Assert (Flags.UV_CP = TMC_Types.False, "setup clears the power-on charge pump undervoltage flag");
      T.Assert (Flags.VM_UVLO = TMC_Types.False, "setup clears the power-on VM undervoltage flag");
   end Test_Setup_Clears_Power_On_Flags;

   procedure Test_Stalled_Manager_Release (T : in out Trendy_Test.Operation'Class) is
      Motor          : constant Motor_Name := Motor_Name'First;
      Registers      : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Emitter        : Status_Manager.Status_Emitter;
      Orphan         : UART_Motor_Manager_Pointers.Ref;
      Read_Stalled   : Boolean := False;
      Release_Failed : Boolean := False;
      Disabled       : Boolean;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;

      begin
         declare
            Manager : TMC_Motor_Manager;
         begin
            Manager.Kind := TMC2240_UART_Kind;
            Manager.Motor := Motor;
            Manager.UART.Set (Create_UART_Manager'Access);
            Manager.CHOPCONF := Registers.CHOPCONF;
            Manager.Started := True;
            Manager.UART.Get.Setup (Registers, Motor, Emitter);
            --  Emitter is in no status collection, so no poll may get a reply. Setup gave GSTAT one by writing it.
            TMC2240_Test_UART.Forget (GSTAT_Address);

            --  The first status poll gets stuck in its UART read.
            TMC2240_Test_UART.Reads.Reset (Worker_Release_Test_Support.Stall);
            Manager.UART.Get.Start_Polling;
            Read_Stalled := Worker_Release_Test_Support.Read_Seen (TMC2240_Test_UART.Reads, Timeout => 30.0);
            Orphan := Manager.UART;
         end;
      exception
         when Program_Error =>
            --  Finalize gives up on the manager, which is re-raised as Program_Error after leaving the block.
            Release_Failed := True;
      end;
      Disabled := TMC2240_Test_UART.CHOPCONF.TOFF = Disable_Driver;

      --  Let the abandoned manager finish its read and stop it, so that it cannot keep the test program running.
      TMC2240_Test_UART.Reads.Reset (Worker_Release_Test_Support.Succeed);
      select
         Orphan.Get.Stop;
      or
         delay 30.0;
      end select;
      declare
         use type Ada.Real_Time.Time;
         Deadline : constant Ada.Real_Time.Time := Ada.Real_Time.Clock + Ada.Real_Time.Seconds (30);
      begin
         while not Orphan.Get.Element.all'Terminated and then Ada.Real_Time.Clock < Deadline loop
            delay 0.001;
         end loop;
      end;

      T.Assert (Read_Stalled, "the manager polls the driver");
      T.Assert (Release_Failed, "release gives up on a manager stuck in a UART call");
      T.Assert (Worker_Was_Abandoned, "giving up on the manager stops the controller from starting another run");
      T.Assert (not Disabled, "release does not wait on the stuck UART to disable the driver");
      T.Assert (Orphan.Get.Element.all'Terminated, "the abandoned manager stops once its read returns");
   end Test_Stalled_Manager_Release;

   protected Status_Read_Log is
      procedure Clear;
      --  Forget the messages kept so far.

      procedure Add (Message : String);
      --  Keep Message if it is about the status reads of a motor driver.

      function Count return Natural;
      --  Return the number of messages kept since the last Clear.

      function Last return String;
      --  Return the last message kept, or "" if none has been.
   private
      Kept         : Natural := 0;
      Last_Message : Ada.Strings.Unbounded.Unbounded_String;
   end Status_Read_Log;

   protected body Status_Read_Log is
      procedure Clear is
      begin
         Kept := 0;
         Last_Message := Ada.Strings.Unbounded.Null_Unbounded_String;
      end Clear;

      procedure Add (Message : String) is
      begin
         if Ada.Strings.Fixed.Index (Message, "status of motor driver") /= 0 then
            Kept := Kept + 1;
            Last_Message := Ada.Strings.Unbounded.To_Unbounded_String (Message);
         end if;
      end Add;

      function Count return Natural
      is (Kept);

      function Last return String
      is (Ada.Strings.Unbounded.To_String (Last_Message));
   end Status_Read_Log;

   procedure Record_Log_Message (Message : Virtual_String);
   --  Pass a log message to Status_Read_Log.

   procedure Record_Log_Message (Message : Virtual_String) is
   begin
      Status_Read_Log.Add (VSS.Strings.Conversions.To_UTF_8_String (Message));
   end Record_Log_Message;

   procedure Test_Failed_Status_Reads_Are_Logged_Once (T : in out Trendy_Test.Operation'Class) is
      use type Ada.Real_Time.Time;

      Motor        : constant Motor_Name := Motor_Name'First;
      Registers    : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Emitter      : Status_Manager.Status_Emitter;
      Log_Handle   : My_Logger.Handle;
      Logged       : Boolean := False;
      Polled_Again : Boolean := False;
      Count        : Natural;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;
      Status_Read_Log.Clear;
      Log_Handle.Set_Receiver (Record_Log_Message'Unrestricted_Access);

      declare
         Manager : TMC_Motor_Manager;
      begin
         Manager.Kind := TMC2240_UART_Kind;
         Manager.Motor := Motor;
         Manager.UART.Set (Create_UART_Manager'Access);
         Manager.CHOPCONF := Registers.CHOPCONF;
         Manager.Started := True;
         Manager.UART.Get.Setup (Registers, Motor, Emitter);
         --  Emitter is in no status collection, so no poll may get a reply. Setup gave GSTAT one by writing it.
         TMC2240_Test_UART.Forget (GSTAT_Address);

         --  Nothing else writes the status registers, so the simulated driver answers none of their reads.
         Manager.UART.Get.Start_Polling;
         declare
            Deadline : constant Ada.Real_Time.Time := Ada.Real_Time.Clock + Ada.Real_Time.Seconds (30);
         begin
            while Status_Read_Log.Count = 0 and then Ada.Real_Time.Clock < Deadline loop
               delay 0.001;
            end loop;
         end;
         Logged := Status_Read_Log.Count > 0;

         --  The message comes after the poll's last read, so a read counted from now on is from a later poll, which
         --  fails as well. Give that poll time to end and its message, if any, to arrive.
         TMC2240_Test_UART.Reads.Reset (Worker_Release_Test_Support.Succeed);
         Polled_Again := Worker_Release_Test_Support.Read_Seen (TMC2240_Test_UART.Reads, Timeout => 30.0);
         delay 1.0;
      end;
      Count := Status_Read_Log.Count;

      T.Assert (Logged, "a failed status read is logged");
      T.Assert (Polled_Again, "the manager keeps polling after a failed status read");
      T.Assert (Count = 1, "failing status reads are logged once, got" & Count'Image & " messages");
      T.Assert
        (Ada.Strings.Fixed.Index (Status_Read_Log.Last, "No response from motor driver") /= 0,
         "the message keeps the UART error: " & Status_Read_Log.Last);
      T.Assert
        (TMC2240_Test_UART.Reported_Error_Count = 0, "a failed status read is not reported as a hardware failure");
   end Test_Failed_Status_Reads_Are_Logged_Once;

   procedure Test_Release_With_Shared_UART_Stalled (T : in out Trendy_Test.Operation'Class) is
      use type Ada.Real_Time.Time;

      Motor          : constant Motor_Name := Motor_Name'First;
      Registers      : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Emitter        : Status_Manager.Status_Emitter;
      Stalled_Orphan : UART_Motor_Manager_Pointers.Ref;
      Idle_Orphan    : UART_Motor_Manager_Pointers.Ref;
      Read_Stalled   : Boolean := False;
      Release_Failed : Boolean := False;
      Disabled       : Boolean;
      Late_Disable   : Boolean := False;
      Deadline       : Ada.Real_Time.Time;

      procedure Start_Manager (Manager : in out TMC_Motor_Manager);
      --  Give Manager a task and write the driver registers through it, as starting the module does.

      procedure Start_Manager (Manager : in out TMC_Motor_Manager) is
      begin
         Manager.Kind := TMC2240_UART_Kind;
         Manager.Motor := Motor;
         Manager.UART.Set (Create_UART_Manager'Access);
         Manager.CHOPCONF := Registers.CHOPCONF;
         Manager.Started := True;
         Manager.UART.Get.Setup (Registers, Motor, Emitter);
      end Start_Manager;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;

      begin
         declare
            --  The test UART is a single bus, so these managers stand for two drivers that share a UART. Idle is
            --  declared last so that it is finalized first, while Stalled still holds the bus.
            Stalled : TMC_Motor_Manager;
            Idle    : TMC_Motor_Manager;
         begin
            Start_Manager (Stalled);
            Start_Manager (Idle);
            --  Emitter is in no status collection, so no poll may get a reply. Setup gave GSTAT one by writing it.
            TMC2240_Test_UART.Forget (GSTAT_Address);

            --  Stalled's first status poll gets stuck holding the bus. Idle does not poll, as a manager between polls
            --  does not, so it accepts Stop at once.
            TMC2240_Test_UART.Reads.Reset (Worker_Release_Test_Support.Stall);
            Stalled.UART.Get.Start_Polling;
            Read_Stalled := Worker_Release_Test_Support.Read_Seen (TMC2240_Test_UART.Reads, Timeout => 30.0);
            Stalled_Orphan := Stalled.UART;
            Idle_Orphan := Idle.UART;
         end;
      exception
         when Program_Error =>
            --  Finalize gives up on the managers, which is re-raised as Program_Error after leaving the block.
            Release_Failed := True;
      end;
      Disabled := TMC2240_Test_UART.CHOPCONF.TOFF = Disable_Driver;

      --  Free the bus, then let the abandoned managers finish so that they cannot keep the test program running or
      --  reach the bus during a later test.
      TMC2240_Test_UART.Reads.Reset (Worker_Release_Test_Support.Succeed);
      select
         Idle_Orphan.Get.Finish (Late_Disable);
      or
         delay 30.0;
      end select;
      select
         Stalled_Orphan.Get.Stop;
      or
         delay 30.0;
      end select;
      Deadline := Ada.Real_Time.Clock + Ada.Real_Time.Seconds (30);
      while not (Idle_Orphan.Get.Element.all'Terminated and Stalled_Orphan.Get.Element.all'Terminated)
        and then Ada.Real_Time.Clock < Deadline
      loop
         delay 0.001;
      end loop;

      T.Assert (Read_Stalled, "the first manager polls the driver");
      T.Assert (Release_Failed, "release gives up on a driver disable that waits for the stalled bus");
      T.Assert (Worker_Was_Abandoned, "giving up on the disable stops the controller from starting another run");
      T.Assert (not Disabled, "the disable cannot reach the driver while the bus is stalled");
      T.Assert (Late_Disable, "the abandoned disable reaches the driver once the bus is free");
      T.Assert
        (Idle_Orphan.Get.Element.all'Terminated and Stalled_Orphan.Get.Element.all'Terminated,
         "the abandoned managers stop once the bus is free");
   end Test_Release_With_Shared_UART_Stalled;

   procedure Test_Malformed_Replies_Are_UART_Errors (T : in out Trendy_Test.Operation'Class) is
      Motor     : constant Motor_Name := Motor_Name'First;
      Registers : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => (IRUN => 0.5, others => <>),
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor,
           Distance_Per_Step   => 0.01 * mm);
      Write     : constant UART_Data_Message :=
        (Bytes_Mode => False,
         Content    => (Register => CHOPCONF_Address, CHOPCONF_Data => Registers.CHOPCONF, others => <>));

      procedure Check (Name : String; Keep_CRC_Valid : Boolean);
      --  Give a write's readback and then a read's reply an unassigned register address and check that both fail with
      --  TMC_UART_Error, which the callers turn into recoverable errors.

      procedure Check (Name : String; Keep_CRC_Valid : Boolean) is
         Write_Rejected : Boolean := False;
         Read_Rejected  : Boolean := False;
      begin
         TMC2240_Test_UART.Reset;
         TMC2240_Test_UART.Corrupt_Next_Readback (CHOPCONF_Address, Keep_CRC_Valid);
         begin
            Write_And_Validate (Write, Motor);
         exception
            when TMC_UART_Error =>
               Write_Rejected := True;
         end;

         TMC2240_Test_UART.Corrupt_Next_Readback (CHOPCONF_Address, Keep_CRC_Valid);
         begin
            declare
               Reply : constant UART_Data_Message := Read (CHOPCONF_Address, Motor);
               pragma Unreferenced (Reply);
            begin
               null;
            end;
         exception
            when TMC_UART_Error =>
               Read_Rejected := True;
         end;

         T.Assert (Write_Rejected, Name & ": a readback with an unassigned register address fails the write");
         T.Assert (Read_Rejected, Name & ": a reply with an unassigned register address fails the read");
      exception
         when E : Constraint_Error =>
            T.Fail
              (Name & ": a malformed reply must raise TMC_UART_Error, got " & Ada.Exceptions.Exception_Message (E));
      end Check;
   begin
      T.Register (Parallelize => False);

      Check ("bad CRC", Keep_CRC_Valid => False);
      Check ("matching CRC", Keep_CRC_Valid => True);
   end Test_Malformed_Replies_Are_UART_Errors;

   procedure Test_Supply_Voltage_Check (T : in out Trendy_Test.Operation'Class) is
      Motor : constant Motor_Name := Motor_Name'First;

      Derived_24V : constant User_Config_TMC2240 :=
        (CHM    =>
           (Kind        => SpreadCycle,
            SpreadCycle => (Kind => Derived, Derived => (Input_Voltage => 24.0 * volt, others => <>))),
         others => <>);

      function Reading (Volts : Dimensionless) return ADC_V_Supply_Volts_Type
      is (ADC_V_Supply_Volts_Type (Volts));

      procedure Check
        (Name           : String;
         Config         : User_Config_TMC2240;
         Enabled        : Boolean;
         Supply         : Dimensionless;
         Expected_Error : String);
      --  A negative Supply leaves ADC_VSUPPLY_AIN without a reply, so the check must not read it. Expected_Error is
      --  a fragment of the mismatch error, or empty if the check must pass.

      procedure Check
        (Name           : String;
         Config         : User_Config_TMC2240;
         Enabled        : Boolean;
         Supply         : Dimensionless;
         Expected_Error : String) is
      begin
         TMC2240_Test_UART.Reset;
         if Supply >= 0.0 then
            TMC2240_Test_UART.Set_Supply_Voltage (Reading (Supply));
         end if;

         Check_Supply_Voltages
           ((Motors => [others => (Fixed_Kind => TMC2240_UART_Kind, TMC2240_Parameters => Config)]),
            [others => Enabled]);
         T.Assert (Expected_Error = "", Name & ": expected an error containing '" & Expected_Error & "'");
      exception
         when E : Hardware_Config_Mismatch_Error =>
            T.Assert
              (Expected_Error /= ""
               and then Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (E), Expected_Error) /= 0,
               Name & ": unexpected error: " & Ada.Exceptions.Exception_Message (E));
         when E : TMC_UART_Error =>
            T.Fail (Name & ": unexpected UART failure: " & Ada.Exceptions.Exception_Message (E));
      end Check;
   begin
      T.Register (Parallelize => False);

      Check ("matching supply", Derived_24V, True, 24.1, "");
      Check ("supply 9% low", Derived_24V, True, 21.84, "");
      Check ("supply 9% high", Derived_24V, True, 26.16, "");
      Check ("supply 11% low", Derived_24V, True, 21.36, "Input_Voltage is 24.00 V");
      Check ("supply 11% high", Derived_24V, True, 26.64, "Input_Voltage is 24.00 V");
      Check ("12 V supply", Derived_24V, True, 12.0, "Motor " & Motor'Image & " supply voltage is 12.0");
      Check ("disabled motor", Derived_24V, False, -1.0, "");
      Check
        ("manual SpreadCycle",
         (CHM => (Kind => SpreadCycle, SpreadCycle => (Kind => Manual, Manual => <>)), others => <>),
         True,
         -1.0,
         "");
      Check
        ("constant off-time",
         (CHM => (Kind => Constant_Off_Time, Constant_Off_Time => <>), others => <>),
         True,
         -1.0,
         "");

      TMC2240_Test_UART.Reset;
      begin
         Check_Supply_Voltages
           ((Motors => [others => (Fixed_Kind => TMC2240_UART_Kind, TMC2240_Parameters => Derived_24V)]),
            [others => True]);
         T.Fail ("a missing supply reading must not pass the check");
      exception
         when TMC_UART_Error =>
            null;
      end;
   end Test_Supply_Voltage_Check;

   function Normal_Registers (Config : User_Config_TMC2240) return Homing_Registers;
   --  Return the homing registers as initialization leaves them for Config on the first motor.

   function Normal_Registers (Config : User_Config_TMC2240) return Homing_Registers is
      Defaults : constant TMC2240_Registers :=
        Generate_Default_Registers
          (Config              => Config,
           Motor_Enabled       => True,
           Report_Config_Error => Ignore_Config_Error'Access,
           Motor               => Motor_Name'First,
           Distance_Per_Step   => 0.01 * mm);
   begin
      return
        (GCONF      => Defaults.GCONF,
         IHOLD_IRUN => Defaults.IHOLD_IRUN,
         TPWMTHRS   => Defaults.TPWMTHRS,
         TCOOLTHRS  => Defaults.TCOOLTHRS,
         THIGH      => Defaults.THIGH,
         COOLCONF   =>
           (SEMIN      => 0,
            Reserved_1 => 0,
            SEUP       => 0,
            Reserved_2 => 0,
            SEMAX      => 0,
            Reserved_3 => 0,
            SEDN       => 0,
            SEIMIN     => 0,
            SGT        => 5,
            Reserved_4 => 0,
            SFILT      => TMC_Types.False,
            Reserved_5 => 0),
         SG4_THRS   =>
           (SG4_Thrs => 7, SG4_Filt_En => TMC_Types.False, SG_Angle_Offset => TMC_Types.False, Reserved_2 => 0));
   end Normal_Registers;

   function Create_Instance (Config : User_Config_TMC2240) return My_Modules.Module_Instance_Shared_Pointers.Ref;
   --  Create an initialized but not started instance where every motor is an enabled TMC2240 motor with Config.

   function Create_Instance (Config : User_Config_TMC2240) return My_Modules.Module_Instance_Shared_Pointers.Ref is
      Motor_Drivers_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Motor_Drivers_Instance (Enabled => True);
      Emitter           : Status_Manager.Status_Emitter;

      function Create return My_Modules.Module_Instance_Parent'Class;

      function Create return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Config_In                         =>
                 (Motors => [others => (Fixed_Kind => TMC2240_UART_Kind, TMC2240_Parameters => Config)]),
               Motor_Drivers_Module_Instance_Ref => Motor_Drivers_Ref,
               Report_Config_Error               => Ignore_Config_Error'Access,
               Status_Emitter_In                 => Emitter);
         end return;
      end Create;
   begin
      return Result : My_Modules.Module_Instance_Shared_Pointers.Ref do
         Result.Set (Create'Access);
      end return;
   end Create_Instance;

   procedure Test_Homing_Keeps_StallGuard_Active (T : in out Trendy_Test.Operation'Class) is
      Motor : constant Motor_Name := Motor_Name'First;

      SG4 : constant Homing_Driver_Parameters :=
        (Kind => StallGuard4_Homing_Detector, Motor => Motor, Enable_Filter => True, SG4_Threshold => 100);
      SG2 : constant Homing_Driver_Parameters :=
        (Kind => StallGuard2_Homing_Detector, Motor => Motor, Enable_Filter => True, SG2_Threshold => -3);

      --  THIGH is 50 mm/s and TPWMTHRS is 20 mm/s, both well below a typical homing velocity.
      SpreadCycle_Normal : constant Homing_Registers :=
        Normal_Registers ((IRUN => 0.5, IRUN_During_Homing => 0.25, THIGH => 50.0 * mm / s, others => <>));
      Hybrid_Normal      : constant Homing_Registers :=
        Normal_Registers
          ((IRUN               => 0.5,
            IRUN_During_Homing => 0.25,
            THIGH              => 50.0 * mm / s,
            StealthChop2       => (Kind => Enabled, Parameters => (TPWMTHRS => 20.0 * mm / s, others => <>)),
            others             => <>));
   begin
      T.Register (Parallelize => False);

      T.Assert
        (SpreadCycle_Normal.TPWMTHRS.T_PWM_Thrs = TMC_Types.Unsigned_20'Last
         and then SpreadCycle_Normal.THIGH.T_High /= 0
         and then Hybrid_Normal.TPWMTHRS.T_PWM_Thrs /= 0,
         "the normal registers limit StealthChop2 and stall detection by velocity");

      declare
         Homing : constant Homing_Registers := Registers_For_Homing (SpreadCycle_Normal, SG4, 0.25);
      begin
         T.Assert (Homing.GCONF.En_PWM_Mode = TMC_Types.True, "StallGuard4 homing enables StealthChop2");
         T.Assert
           (Homing.TPWMTHRS.T_PWM_Thrs = 0, "StallGuard4 homing keeps StealthChop2 active at every velocity");
         T.Assert (Homing.THIGH.T_High = 0, "StallGuard4 homing disables the high-velocity mode");
         T.Assert (Homing.TCOOLTHRS.T_Cool_Thrs = TMC_Types.Unsigned_20'Last, "stall detection has no lower limit");
         T.Assert (Homing.GCONF.Diag0_Stall = TMC_Types.True, "the stall output is routed to DIAG0");
         T.Assert (Homing.IHOLD_IRUN.I_Run = 7, "the homing run current is installed");
         T.Assert
           (Homing.SG4_THRS.SG4_Thrs = 100 and then Homing.SG4_THRS.SG4_Filt_En = TMC_Types.True,
            "the StallGuard4 threshold and filter are installed");
         T.Assert (Homing.COOLCONF = SpreadCycle_Normal.COOLCONF, "StallGuard4 homing leaves COOLCONF unchanged");
      end;

      T.Assert
        (Registers_For_Homing (Hybrid_Normal, SG4, 0.25).TPWMTHRS.T_PWM_Thrs = 0,
         "StallGuard4 homing overrides a finite TPWMTHRS");

      declare
         Homing : constant Homing_Registers := Registers_For_Homing (Hybrid_Normal, SG2, 0.25);
      begin
         T.Assert (Homing.GCONF.En_PWM_Mode = TMC_Types.False, "StallGuard2 homing disables StealthChop2");
         T.Assert (Homing.THIGH.T_High = 0, "StallGuard2 homing disables the high-velocity mode");
         T.Assert
           (Homing.TPWMTHRS = Hybrid_Normal.TPWMTHRS, "StallGuard2 homing has no reason to change TPWMTHRS");
         T.Assert
           (Homing.COOLCONF.SGT = 125 and then Homing.COOLCONF.SFILT = TMC_Types.True,
            "the StallGuard2 threshold and filter are installed");
         T.Assert (Homing.SG4_THRS = Hybrid_Normal.SG4_THRS, "StallGuard2 homing leaves SG4_THRS unchanged");
      end;

      TMC2240_Test_UART.Reset;
      Write_Homing_Registers (Registers_For_Homing (Hybrid_Normal, SG4, 0.25), Motor);
      T.Assert
        (TMC2240_Test_UART.Last_Write (TPWMTHRS_Address).Content.TPWMTHRS_Data.T_PWM_Thrs = 0
         and then TMC2240_Test_UART.Last_Write (THIGH_Address).Content.THIGH_Data.T_High = 0,
         "configuring homing writes the overridden velocity thresholds");
      Write_Homing_Registers (Hybrid_Normal, Motor);
      T.Assert
        (TMC2240_Test_UART.Last_Write (TPWMTHRS_Address).Content.TPWMTHRS_Data = Hybrid_Normal.TPWMTHRS
         and then TMC2240_Test_UART.Last_Write (THIGH_Address).Content.THIGH_Data = Hybrid_Normal.THIGH,
         "restoring after homing writes the normal velocity thresholds back");
   end Test_Homing_Keeps_StallGuard_Active;

   procedure Test_Homing_UART_Failures_Are_Recoverable (T : in out Trendy_Test.Operation'Class) is
      Motor  : constant Motor_Name := Motor_Name'First;
      SG2    : constant Homing_Driver_Parameters :=
        (Kind => StallGuard2_Homing_Detector, Motor => Motor, Enable_Filter => False, SG2_Threshold => 0);
      Config : constant User_Config_TMC2240 := (IRUN => 0.5, IRUN_During_Homing => 0.25, others => <>);
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;

      declare
         Normal       : constant Homing_Registers := Normal_Registers (Config);
         Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;

         procedure Expect_Reported_Failure (Name : String; Reports : Natural);
         --  Check that the failed call reported its UART error, which brings the count of reported errors to Reports.

         procedure Expect_Reported_Failure (Name : String; Reports : Natural) is
         begin
            T.Assert
              (TMC2240_Test_UART.Reported_Error_Count = Reports,
               Name
               & ": expected"
               & Reports'Image
               & " reported errors, got"
               & TMC2240_Test_UART.Reported_Error_Count'Image);
            T.Assert
              (Ada.Strings.Fixed.Index (TMC2240_Test_UART.Last_Reported_Error_Message, "No response from motor driver")
               /= 0,
               Name & ": the report keeps the UART error: " & TMC2240_Test_UART.Last_Reported_Error_Message);
         end Expect_Reported_Failure;
      begin
         Instance_Ref := Create_Instance (Config);

         --  The simulated driver has no registers yet, so saving the normal registers gets no reply.
         begin
            Module_Instance (Instance_Ref.Get.Element.all).Configure_Homing (SG2);
            T.Fail ("configuring homing must fail when the driver does not answer");
         exception
            when Hardware_Communication_Error =>
               Expect_Reported_Failure ("configure", 1);
         end;

         Write_Homing_Registers (Normal, Motor);
         Module_Instance (Instance_Ref.Get.Element.all).Configure_Homing (SG2);
         T.Assert
           (TMC2240_Test_UART.Last_Write (GCONF_Address).Content.GCONF_Data.Diag0_Stall = TMC_Types.True,
            "configuring homing succeeds once the driver answers");

         TMC2240_Test_UART.Drop_Next_Readback (GCONF_Address);
         begin
            Module_Instance (Instance_Ref.Get.Element.all).Restore_After_Homing (SG2);
            T.Fail ("restoring after homing must fail when a readback is lost");
         exception
            when Hardware_Communication_Error =>
               Expect_Reported_Failure ("restore", 2);
         end;

         --  The failed restore keeps the saved registers, so cancellation restores them again.
         TMC2240_Test_UART.Drop_Next_Readback (GCONF_Address);
         begin
            Module_Instance (Instance_Ref.Get.Element.all).Handle_Cancel (0, 0, [others => 0.0 * mm]);
            T.Fail ("cancellation must fail when a restoring readback is lost");
         exception
            when Hardware_Communication_Error =>
               Expect_Reported_Failure ("cancel", 3);
         end;

         Module_Instance (Instance_Ref.Get.Element.all).Handle_Cancel (0, 0, [others => 0.0 * mm]);
         T.Assert (TMC2240_Test_UART.Reported_Error_Count = 3, "a successful cancellation reports nothing");
         T.Assert
           (TMC2240_Test_UART.Last_Write (GCONF_Address).Content.GCONF_Data = Normal.GCONF
            and then TMC2240_Test_UART.Last_Write (IHOLD_IRUN_Address).Content.IHOLD_IRUN_Data = Normal.IHOLD_IRUN,
            "cancellation writes the normal registers back");
      end;
   exception
      when E : TMC_UART_Error =>
         T.Fail
           ("a UART error must reach the caller as Hardware_Communication_Error: "
            & Ada.Exceptions.Exception_Message (E));
   end Test_Homing_UART_Failures_Are_Recoverable;

   procedure Test_StallGuard2_Requires_SpreadCycle (T : in out Trendy_Test.Operation'Class) is
      Motor                    : constant Motor_Name := Motor_Name'First;
      SG2                      : constant Homing_Driver_Parameters :=
        (Kind => StallGuard2_Homing_Detector, Motor => Motor, Enable_Filter => False, SG2_Threshold => 0);
      SpreadCycle_Config       : constant User_Config_TMC2240 :=
        (IRUN => 0.5, IRUN_During_Homing => 0.25, others => <>);
      Constant_Off_Time_Config : constant User_Config_TMC2240 :=
        (IRUN               => 0.5,
         IRUN_During_Homing => 0.25,
         CHM                => (Kind => Constant_Off_Time, Constant_Off_Time => <>),
         others             => <>);
      Refused                  : Boolean := False;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;

      declare
         SpreadCycle_Ref       : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           Create_Instance (SpreadCycle_Config);
         Constant_Off_Time_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           Create_Instance (Constant_Off_Time_Config);
      begin
         T.Assert
           (Module_Instance (SpreadCycle_Ref.Get.Element.all).SpreadCycle_Is_Selected_In_Config (Motor)
            and then
              not Module_Instance (Constant_Off_Time_Ref.Get.Element.all).SpreadCycle_Is_Selected_In_Config (Motor),
            "only a SpreadCycle CHM selects SpreadCycle");

         --  The constant off-time chopper is all that clearing En_PWM_Mode would leave StallGuard2 with.
         begin
            Module_Instance (Constant_Off_Time_Ref.Get.Element.all).Configure_Homing (SG2);
         exception
            when Constraint_Error =>
               Refused := True;
         end;
         T.Assert (Refused, "StallGuard2 homing is refused for a constant off-time chopper");
         T.Assert (not TMC2240_Test_UART.Was_Written (GCONF_Address), "the refused homing writes no register");
      end;
   end Test_StallGuard2_Requires_SpreadCycle;

   procedure Test_Release_Stops_StallGuard_Capture (T : in out Trendy_Test.Operation'Class) is
      Motor  : constant Motor_Name := Motor_Name'First;
      SG2    : constant Homing_Driver_Parameters :=
        (Kind => StallGuard2_Homing_Detector, Motor => Motor, Enable_Filter => False, SG2_Threshold => 0);
      Config : constant User_Config_TMC2240 := (IRUN => 0.5, IRUN_During_Homing => 0.25, others => <>);
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;
      Write_Homing_Registers (Normal_Registers (Config), Motor);

      --  A run can end, and its modules be released, between the blocks that begin and end a capture.
      declare
         Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Config);
      begin
         Module_Instance (Instance_Ref.Get.Element.all).Begin_StallGuard_Capture (SG2);
         T.Assert (TMC2240_Test_UART.Capture_Running, "the capture starts");
      end;

      T.Assert
        (not TMC2240_Test_UART.Capture_Running, "releasing the module stops a running capture, which holds the UART");
   end Test_Release_Stops_StallGuard_Capture;

   procedure Test_Failed_StallGuard_Capture_Start (T : in out Trendy_Test.Operation'Class) is
      Motor  : constant Motor_Name := Motor_Name'First;
      SG2    : constant Homing_Driver_Parameters :=
        (Kind => StallGuard2_Homing_Detector, Motor => Motor, Enable_Filter => False, SG2_Threshold => 0);
      Config : constant User_Config_TMC2240 := (IRUN => 0.5, IRUN_During_Homing => 0.25, others => <>);
      Failed : Boolean := False;
   begin
      T.Register (Parallelize => False);
      TMC2240_Test_UART.Reset;
      Write_Homing_Registers (Normal_Registers (Config), Motor);

      --  A start that raises has ended whatever it started, so Prunt must not stop it later: a board's stop after a
      --  failed start could end a bus access that another caller holds.
      declare
         Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Instance (Config);
         Instance     : Module_Instance renames Module_Instance (Instance_Ref.Get.Element.all);
      begin
         TMC2240_Test_UART.Fail_Next_Capture_Start;
         begin
            Instance.Begin_StallGuard_Capture (SG2);
         exception
            when Hardware_Communication_Error =>
               Failed := True;
         end;
         T.Assert (Failed, "an unconfirmed start reaches the caller as Hardware_Communication_Error");

         Failed := False;
         begin
            declare
               Unused : TMC2240_Capture;
            begin
               Instance.End_StallGuard_Capture (Motor, Unused);
            end;
         exception
            when Constraint_Error =>
               Failed := True;
         end;
         T.Assert (Failed, "a failed start leaves no capture to end");

         Instance.Handle_Cancel
           (Executed_Corner_ID => 0, Cancellation_Barrier_ID => 0, Current_Position => [others => 0.0 * mm]);
         T.Assert (TMC2240_Test_UART.Capture_Stop_Count = 0, "a cancellation after a failed start stops nothing");

         Instance.Begin_StallGuard_Capture (SG2);
         T.Assert (TMC2240_Test_UART.Capture_Running, "a capture can start again after a failed start");
      end;

      T.Assert
        (TMC2240_Test_UART.Capture_Stop_Count = 1 and then not TMC2240_Test_UART.Capture_Running,
         "releasing the module stops only the capture that started");
   end Test_Failed_StallGuard_Capture_Start;

   procedure Test_StallGuard_Capture_Query (T : in out Trendy_Test.Operation'Class) is
      Motor : constant Motor_Name := Motor_Name'First;
      SG4   : constant TMC_Types.TMC2240.UART_Query_Message :=
        StallGuard_Capture_Query
          ((Kind => StallGuard4_Homing_Detector, Motor => Motor, Enable_Filter => False, SG4_Threshold => 100));
      SG2   : constant TMC_Types.TMC2240.UART_Query_Message :=
        StallGuard_Capture_Query
          ((Kind => StallGuard2_Homing_Detector, Motor => Motor, Enable_Filter => False, SG2_Threshold => 0));
   begin
      T.Register;

      T.Assert (StallGuard_Capture_Is_Supported (Motor), "a board with capture callbacks supports capture");
      T.Assert
        (SG4.Content.Register = SG4_RESULT_Address and then SG2.Content.Register = DRV_STATUS_Address,
         "StallGuard4 captures SG4_RESULT and StallGuard2 captures DRV_STATUS");
      T.Assert
        (SG4.Content.Node = Motor_Hardware (Motor).TMC2240_UART_Address
         and then SG4.Content.CRC = TMC_Types.TMC2240.Compute_CRC (SG4)
         and then SG2.Content.CRC = TMC_Types.TMC2240.Compute_CRC (SG2),
         "the capture reads address the motor's driver and carry a valid CRC");
   end Test_StallGuard_Capture_Query;

   procedure Test_StallGuard_Capture_Steps_Per_Read (T : in out Trendy_Test.Operation'Class) is
      SG4 : constant Homing_Driver_Parameters :=
        (Kind => StallGuard4_Homing_Detector, Motor => Motor_Name'First, Enable_Filter => False, SG4_Threshold => 100);
      SG2 : constant Homing_Driver_Parameters :=
        (Kind => StallGuard2_Homing_Detector, Motor => Motor_Name'First, Enable_Filter => False, SG2_Threshold => 0);
   begin
      T.Register;

      T.Assert
        (Steps_Per_StallGuard_Result (SG4, MS_256) = 256
         and then Steps_Per_StallGuard_Result (SG4, MS_16) = 16
         and then Steps_Per_StallGuard_Result (SG4, MS_Full_Steps) = 1,
         "a capture reads once per full step, which is MRES steps");
      T.Assert
        (Steps_Per_StallGuard_Result ((SG4 with delta Enable_Filter => True), MS_16) = 16
         and then Steps_Per_StallGuard_Result (SG2, MS_16) = 16,
         "the StallGuard4 filter and unfiltered StallGuard2 keep one result per full step");
      T.Assert
        (Steps_Per_StallGuard_Result ((SG2 with delta Enable_Filter => True), MS_16) = 64,
         "filtered StallGuard2 gives one result per four full steps");
   end Test_StallGuard_Capture_Steps_Per_Read;

   procedure Test_Unimplemented_Commands_Reject_The_Line (T : in out Trendy_Test.Operation'Class) is
      --  The controller rejects a line whose command raises Gcode_Bad_Inputs_Error, but stops the machine for any
      --  other exception, and print files for other firmware send these commands.
      Planner : Worker_Release_Test_Support.Unused_Planner;
      No_Int  : constant Gcode_Optional_Integer := (Present => False);
      No_Flag : constant Gcode_Optional_No_Value := (Present => False);
      No_Real : constant Gcode_Optional_Float := (Present => False);
      Index   : constant Gcode_Arguments.Argument_Integer := 0;
      Name    : constant Virtual_String := "X";

      procedure Check (Command : String; Run : not null access procedure);
      --  Assert that Run raises Gcode_Bad_Inputs_Error.

      procedure Check (Command : String; Run : not null access procedure) is
         Rejected : Boolean := False;
         Raised   : Ada.Strings.Unbounded.Unbounded_String := Ada.Strings.Unbounded.To_Unbounded_String ("nothing");
      begin
         begin
            Run.all;
         exception
            when Gcode_Bad_Inputs_Error =>
               Rejected := True;
            when E : others =>
               Raised := Ada.Strings.Unbounded.To_Unbounded_String (Ada.Exceptions.Exception_Name (E));
         end;
         T.Assert
           (Rejected, Command & " should reject the line, but raised " & Ada.Strings.Unbounded.To_String (Raised));
      end Check;

      procedure M569 is
      begin
         Set_TMC_Stepping_Mode (Planner, No_Int, No_Flag, No_Flag, No_Flag, No_Flag, No_Int, No_Int);
      end M569;

      procedure M569_By_Index is
      begin
         Set_TMC_Stepping_Mode (Planner, No_Int, Index);
      end M569_By_Index;

      procedure M569_By_Name is
      begin
         Set_TMC_Stepping_Mode (Planner, No_Int, Name);
      end M569_By_Name;

      procedure M906 is
      begin
         Set_TMC_Current (Planner, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int);
      end M906;

      procedure M912 is
      begin
         Clear_TMC_OT_Prewarn (Planner, No_Int, No_Flag, No_Flag, No_Flag, No_Flag);
      end M912;

      procedure M912_By_Index is
      begin
         Clear_TMC_OT_Prewarn (Planner, No_Int, Index);
      end M912_By_Index;

      procedure M912_By_Name is
      begin
         Clear_TMC_OT_Prewarn (Planner, No_Int, Name);
      end M912_By_Name;

      procedure M913 is
      begin
         Set_Hybrid_Threshold
           (Planner, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int);
      end M913;

      procedure M919 is
      begin
         Set_TMC_Chopper_Timing
           (Planner,
            No_Int,
            No_Real,
            No_Int,
            No_Int,
            No_Int,
            No_Flag,
            No_Flag,
            No_Flag,
            No_Flag,
            No_Flag,
            No_Flag,
            No_Flag,
            No_Flag,
            No_Flag);
      end M919;

      procedure M919_By_Index is
      begin
         Set_TMC_Chopper_Timing (Planner, No_Int, No_Real, No_Int, Index);
      end M919_By_Index;

      procedure M919_By_Name is
      begin
         Set_TMC_Chopper_Timing (Planner, No_Int, No_Real, No_Int, Name);
      end M919_By_Name;

      procedure M920 is
      begin
         Set_TMC_Homing_Current
           (Planner, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int, No_Int);
      end M920;
   begin
      T.Register;

      Check ("M569", M569'Access);
      Check ("M569 by index", M569_By_Index'Access);
      Check ("M569 by name", M569_By_Name'Access);
      Check ("M906", M906'Access);
      Check ("M912", M912'Access);
      Check ("M912 by index", M912_By_Index'Access);
      Check ("M912 by name", M912_By_Name'Access);
      Check ("M913", M913'Access);
      Check ("M919", M919'Access);
      Check ("M919 by index", M919_By_Index'Access);
      Check ("M919 by name", M919_By_Name'Access);
      Check ("M920", M920'Access);
   end Test_Unimplemented_Commands_Reject_The_Line;

   procedure Test_Velocity_Thresholds_Use_256_Microsteps (T : in out Trendy_Test.Operation'Class) is
      --  A 40 mm/revolution motor with 200 full steps per revolution moves 0.2 mm per full step. TSTEP counts 12.5 MHz
      --  clock cycles between 1/256 microsteps whatever MRES is, so 100 mm/s is 12.5E6 * (0.2 / 256) / 100 = 97.66
      --  cycles at every MRES.

      procedure Check (Name : String; MRES : Microstep_Resolution_Type; Distance_Per_Step : Length);
      --  Distance_Per_Step is the distance of one step input at MRES.

      procedure Check (Name : String; MRES : Microstep_Resolution_Type; Distance_Per_Step : Length) is
         Registers : constant TMC2240_Registers :=
           Generate_Default_Registers
             (Config              =>
                (IRUN         => 0.5,
                 MRES         => MRES,
                 THIGH        => 100.0 * mm / s,
                 StealthChop2 => (Kind => Enabled, Parameters => (TPWMTHRS => 100.0 * mm / s, others => <>)),
                 others       => <>),
              Motor_Enabled       => True,
              Report_Config_Error => Ignore_Config_Error'Access,
              Motor               => Motor_Name'First,
              Distance_Per_Step   => Distance_Per_Step);
      begin
         T.Assert
           (Registers.TPWMTHRS.T_PWM_Thrs = 97,
            Name & ": TPWMTHRS for 100 mm/s should be 97, got" & Registers.TPWMTHRS.T_PWM_Thrs'Image);
         T.Assert
           (Registers.THIGH.T_High = 97,
            Name & ": THIGH for 100 mm/s should be 97, got" & Registers.THIGH.T_High'Image);
      end Check;
   begin
      T.Register;

      Check ("MS_256", MS_256, 0.2 * mm / 256.0);
      Check ("MS_16", MS_16, 0.2 * mm / 16.0);
      Check ("full steps", MS_Full_Steps, 0.2 * mm);
   end Test_Velocity_Thresholds_Use_256_Microsteps;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Disable_After_Manager_Termination'Unrestricted_Access,
          Test_UART_Failures_Are_Recoverable'Unrestricted_Access,
          Test_Disable_Without_Readback'Unrestricted_Access,
          Test_Setup_Clears_Power_On_Flags'Unrestricted_Access,
          Test_Stalled_Manager_Release'Unrestricted_Access,
          Test_Failed_Status_Reads_Are_Logged_Once'Unrestricted_Access,
          Test_Release_With_Shared_UART_Stalled'Unrestricted_Access,
          Test_Malformed_Replies_Are_UART_Errors'Unrestricted_Access,
          Test_Excessive_Hysteresis_Reports_Config_Error'Unrestricted_Access,
          Test_Derived_Hysteresis_Decodes_IRUN'Unrestricted_Access,
          Test_Constant_Off_Time_Offset_Range'Unrestricted_Access,
          Test_Supply_Voltage_Check'Unrestricted_Access,
          Test_Homing_Keeps_StallGuard_Active'Unrestricted_Access,
          Test_Homing_UART_Failures_Are_Recoverable'Unrestricted_Access,
          Test_Velocity_Thresholds_Use_256_Microsteps'Unrestricted_Access,
          Test_Unimplemented_Commands_Reject_The_Line'Unrestricted_Access,
          Test_StallGuard_Capture_Query'Unrestricted_Access,
          Test_StallGuard_Capture_Steps_Per_Read'Unrestricted_Access,
          Test_Release_Stops_StallGuard_Capture'Unrestricted_Access,
          Test_Failed_StallGuard_Capture_Start'Unrestricted_Access,
          Test_StallGuard2_Requires_SpreadCycle'Unrestricted_Access]);

end Prunt.Default_Modules.TMC2240_Drivers.Test;
