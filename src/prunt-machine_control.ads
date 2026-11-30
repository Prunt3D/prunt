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

package Prunt.Machine_Control is

   --  Machine control requests from the status page of the web interface. html/src/api.ts describes the HTTP form of
   --  each request. There are two sorts, Idle_Request_Kind and Live_Request_Kind.

   type Request_Kind is
     (Jog_Request,
      Home_Request,
      Motors_Off_Request,
      Motors_On_Request,
      Heater_Target_Request,
      Feedrate_Scale_Request,
      Flow_Scale_Request,
      Continue_Request);

   subtype Idle_Request_Kind is Request_Kind range Jog_Request .. Motors_On_Request;
   --  Requests that move the machine or switch its motors. One is only accepted while the machine is fully idle: no
   --  file is queued or running, no interactive command or other request is queued or running, the hardware has
   --  executed everything queued for it, and the machine is not paused. It is then queued in the G-code queue's
   --  control slot, as the G-code processor's task is the only one that feeds the motion planner, and that task calls
   --  the module that does it, Motion, Homing or Motor_Drivers, directly. It is given a command ID, and reports its
   --  progress and any failure through the same command updates as an interactive command. Being accepted only while
   --  idle, it can never wait behind earlier G-code, such as a heater wait, and run long after it was asked for. One
   --  that a file is queued in front of before it starts fails without running.

   subtype Live_Request_Kind is Request_Kind range Heater_Target_Request .. Continue_Request;
   --  Requests that take effect at once, at any time, without the G-code queue or the motion planner, and so get no
   --  command ID. A heater target is set on the hardware as soon as it has been checked. The feedrate and flow scales
   --  are live overrides that the step generator applies to motion as it executes it, on top of the M220 and M221
   --  scales that motion was planned with, moving smoothly to a new value within the limits that the motion was
   --  planned with and the Kinematics module's Maximum_Pause_Overshoot, as a pause moves the speed. Neither applies to
   --  homing or to the motion of an Idle_Request_Kind, which is planned with flushes that turn them off. A continue
   --  ends the M0 or M1 wait for the user that the Dwell module reports as running.

   Maximum_Live_Feedrate_Scale : constant := 1.0;
   --  The live feedrate scale only slows motion down. Speeding up executed motion would multiply its acceleration and
   --  jerk beyond the limits it was planned with.

   Maximum_Live_Flow_Scale_Bound : constant := 2.0;
   --  The largest value of the Kinematics module's Maximum_Live_Flow_Scale setting. That setting is the real limit on
   --  the live flow scale, as the extruder motors' steps are planned with room for that much, and the controller
   --  checks it.

   type Axis_Set is array (Axis_Name) of Boolean;

   type Request (Kind : Request_Kind := Motors_Off_Request) is record
      case Kind is
         when Jog_Request =>
            Axis     : Axis_Name := X_Axis;
            Distance : Length := 0.0 * mm;
            Feedrate : Velocity := 1.0 * mm / s;
            --  Move Axis by Distance from where the machine is, at Feedrate, without changing the G-code modal state.
            --  Neither the M220 and M221 overrides nor the live scales apply.

         when Home_Request =>
            Axes : Axis_Set := [others => False];
            --  The axes to home. With no axis set, every homing axis is homed. E is never set.

         when Motors_Off_Request | Motors_On_Request =>
            null;
            --  Disable or enable every configured motor. Disabling marks the axes they affect unhomed.

         when Heater_Target_Request =>
            Heater : Natural := 0;
            --  The position of the heater in the controller's Heater_Name type.
            Target : Temperature := 0.0 * celsius;

         when Feedrate_Scale_Request | Flow_Scale_Request =>
            Scale : Dimensionless := 1.0;
            --  The new live scale, where 1.0 is 100 %. It is above zero and at most Maximum_Live_Feedrate_Scale or
            --  Maximum_Live_Flow_Scale_Bound.

         when Continue_Request =>
            Wait : Long_Long_Integer := 1;
            --  The number of the wait to end, as the Dwell module's status reports it, which is at least 1. A request
            --  for a wait that has already ended is refused rather than ending a later one.
      end case;
   end record;

   type Parse_Outcome is (Parsed, Unknown_Action, Invalid_Request);

   type Parse_Result (Outcome : Parse_Outcome := Parsed) is record
      case Outcome is
         when Parsed =>
            Parsed_Request : Request;

         when Unknown_Action | Invalid_Request =>
            Message : Virtual_String;
            --  Why the request was refused, for the user.
      end case;
   end record;

   generic
      type Heater_Name is (<>);
   function Parse_Request (Action : String; Request_Body : String) return Parse_Result;
   --  Parse the request named Action, the part of its path after "control/", from its body. Action is one of "jog",
   --  "home", "motors-off", "motors-on", "heater-target", "feedrate-scale", "flow-scale" and "continue". The body is a
   --  UTF-8 JSON object in the units of the status values (mm, mm/s, °C, and scales where 1 is 100 %), naming axes and
   --  heaters by their status keys, which are their 'Image. An empty body is an empty object. Only the checks that
   --  need no machine state are made here: names, that numbers are finite, that a feedrate is positive, that a scale
   --  is in its range, and that a wait number is a positive integer. The modules check the rest, such as homing,
   --  bounds, temperature limits and whether the wait is running.

   type Submission_Result is
     (Accepted, Applied, Rejected, Control_Busy, Gcode_Busy, Machine_Busy, Queue_Claimed, Unavailable);
   --  Accepted: the Idle_Request_Kind request is queued, and is reported through its command ID.
   --  Applied: the Live_Request_Kind request has taken effect.
   --  Rejected: the Live_Request_Kind request was refused, for the reason given with it, such as a heater target out
   --  of the heater's range or a continue for a wait that is not running.
   --  Control_Busy: another machine control request, or an interactive command, is queued and has not started.
   --  Gcode_Busy: the request is an Idle_Request_Kind, and a file is queued or its moves have not all run.
   --  Machine_Busy: the request is an Idle_Request_Kind, and the machine is not otherwise idle: an interactive command
   --  or another request is queued or has not finished, the hardware has not executed everything queued for it, or
   --  the machine is paused.
   --  Queue_Claimed: something other than G-code, such as a setup wizard, has claimed the G-code queue.
   --  Unavailable: the controller is cancelling, shutting down or not running.

end Prunt.Machine_Control;
