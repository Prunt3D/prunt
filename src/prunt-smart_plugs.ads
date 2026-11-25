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

private with Ada.Real_Time;
private with GNATCOLL.JSON;

package Prunt.Smart_Plugs is

   type Provider_Kind is (Tasmota) with Annotate => (Prunt_Config, User_Config);

   subtype Watchdog_Timeout is Positive range 30 .. 3600;

   type Plug_Config is record
      Enabled          : Boolean := False;
      Host             : Virtual_String;
      Provider         : Provider_Kind := Tasmota;
      Watchdog_Seconds : Watchdog_Timeout := 60;
   end record;

   type Controller is tagged limited private;

   task type Worker (Control : not null access Controller) is
      entry Stop;
   end Worker;

   procedure Configure (This : in out Controller; Value : Plug_Config);

   function Status_JSON (This : Controller) return Virtual_String;

   procedure Switch (This : in out Controller; Enabled : Boolean; Accepted : out Boolean);

   procedure Switch (This : in out Controller; Enabled : Boolean; Accepted : out Boolean; Request : out Natural);
   --  As above, and when the request is accepted, set Request to its number: the Accepted_Requests count of the
   --  status from then on, until another request is accepted. A status whose count is Request or later, counting
   --  modulo 2 ** 31, shows the request as busy or shows its result.

   procedure Hold_Power_Off (This : in out Controller; Request : out Natural);
   --  Number a power-off that is held and submitted with Switch only later, as one is until a safe shutdown has
   --  finished, and set Request to its number. Once Switch has submitted a power-off after this, accepted or not, the
   --  Served_Power_Offs count of the status is Request or later, counting modulo 2 ** 31. Other requests leave that
   --  count alone, so a status with an earlier count still shows the power-off as held.

   function Can_Switch (This : Controller) return Boolean;
   --  Return whether configuration has been applied and power requests can be accepted.

   function Valid_Host (Host : Virtual_String) return Boolean;
   --  Accept a DNS name or IPv4 address, optionally followed by a port. No URL paths or credentials.

private

   type Power_State is (Unknown, Off, On);
   type Power_Request is (No_Request, Turn_Off, Turn_On);

   type Request_Count is mod 2 ** 31;

   type Plug_Status is record
      Config            : Plug_Config;
      Power             : Power_State := Unknown;
      Watchdog_Active   : Boolean := False;
      Busy              : Boolean := False;
      Error             : Virtual_String;
      Accepted_Requests : Request_Count := 0;
      --  Requests accepted by Submit so far, wrapping. Shared_State keeps the count and ignores the published value.
      --  A snapshot whose count differs from the one before a request was submitted shows it as Busy or its result.
      Served_Power_Offs : Request_Count := 0;
      --  The number of the last power-off held when Submit took a power-off, wrapping. Shared_State keeps it like
      --  Accepted_Requests. A snapshot whose count has reached a held power-off's number was taken after a power-off
      --  was submitted for it.
   end record;

   type Runtime_State is record
      Power       : Power_State := Unknown;
      Armed       : Boolean := False;
      Last_Feed   : Ada.Real_Time.Time := Ada.Real_Time.Time_First;
      Retry_Off   : Boolean := False;
      Error       : Virtual_String;
      Lease_Error : Virtual_String;
      --  Why a watchdog lease ended or could not be started. Unlike other errors, which a later successful poll
      --  clears, this stays as Error until the next manual request, as power was removed without one.
   end record;

   generic
      with function Request (Host : Virtual_String; Path : String) return GNATCOLL.JSON.JSON_Value;
   procedure Poll (Config : Plug_Config; State : in out Runtime_State; Action : Power_Request);
   --  Run one power/watchdog cycle. The injected Request is to keep this testable.

   protected type Shared_State is
      procedure Configure (Value : Plug_Config);
      procedure Submit (Action : Power_Request; Accepted : out Boolean);
      procedure Submit (Action : Power_Request; Accepted : out Boolean; Request : out Request_Count);
      --  As above, and set Request to the accepted request's number.
      procedure Hold_Power_Off (Request : out Request_Count);
      procedure Take (Config_Out : out Plug_Config; Action : out Power_Request);
      procedure Publish (Value : Plug_Status);
      function Snapshot return Plug_Status;
      function Can_Switch return Boolean;
   private
      Config          : Plug_Config;
      Status          : Plug_Status;
      Pending_Request : Power_Request := No_Request;
      Held_Power_Offs : Request_Count := 0;
   end Shared_State;

   type Controller is tagged limited record
      State : Shared_State;
   end record;

end Prunt.Smart_Plugs;
