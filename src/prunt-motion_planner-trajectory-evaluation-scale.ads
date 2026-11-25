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

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

--  How large the magnitude of the terms of a distance can be, beside the crackle and the duration of the ramp.
--
--  The bounds of Evaluation are relative to the magnitude of the terms which Distance_At_Time sums a distance from:
--  the closed form at the start of a group of stages, taken through at most three stages and the stage itself with
--  the magnitude of their crackle. For a ramp which speeds up from rest, the closed forms are the state of the
--  ramp, which its peaks and its change of speed bound, and the stages of a group last no longer than the ramp. So
--  the magnitude is at most what the bounds of the closed forms come to when taken through the whole duration at
--  the full crackle: a small multiple of the crackle times the fifth power of the duration.

package Prunt.Motion_Planner.Trajectory.Evaluation.Scale
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   function Distance_Scale (R : Ramp) return Real
   is (R.C * (Total_Time (R) * Total_Time (R) * Total_Time (R) * Total_Time (R)) * Total_Time (R));
   --  The crackle times the fourth power of the duration, which bounds the change of speed, times the duration.

   procedure Lemma_Stage_Magnitude (R : Ramp; Stage : Stage_Index)
   with
     Pre  => Is_Ramp (R) and then R.C >= 0.0 and then R.Vs = 0.0,
     Post =>
       Distance_Scale (R) >= 0.0
       and then Distance_Magnitude (R, Stage, Stage_Time (R, Stage)) >= 0.0
       and then Distance_Magnitude (R, Stage, Stage_Time (R, Stage)) <= 3.0 * Distance_Scale (R);
   --  The magnitude of the terms of the distance at the end of a stage of a ramp which speeds up from rest.

end Prunt.Motion_Planner.Trajectory.Evaluation.Scale;
