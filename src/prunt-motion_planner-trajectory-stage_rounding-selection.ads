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

--  The stage which the evaluation functions of Prunt.Motion_Planner.Trajectory.Profiles find a time in.
--
--  Lemma_Boundary says that a sum of phase times with which the functions compare the time, as the code
--  writes it, is tracked as the boundary which it stands for, and that none of its operations overflows.
--  Lemma_Selected says what the functions know where they call the nested function of a stage: the time is
--  between two such sums, Lower and Upper, and the time into the stage is the time less Lower. The sums
--  are parameters, so that a call names the values which the function has computed, and the
--  postcondition says what they have to be.
--
--  The lemmas were written by a script from the sums of the code. Nothing rests on the script: the
--  postconditions name the sums, and a caller has to show that its own are those.

package Prunt.Motion_Planner.Trajectory.Stage_Rounding.Selection
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   procedure Lemma_Boundary_2 (T1, T2, T3, T4 : Raw)
   with Post => (if Times_OK (T1, T2, T3, T4) then Boundary_Tracked (T1, T1, T2, T3, T4, 2));

   procedure Lemma_Boundary_3 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4) then In_Range (T1 + T2) and then Boundary_Tracked (T1 + T2, T1, T2, T3, T4, 3));

   procedure Lemma_Boundary_4 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (2.0 * T1)
          and then In_Range (2.0 * T1 + T2)
          and then Boundary_Tracked (2.0 * T1 + T2, T1, T2, T3, T4, 4));

   procedure Lemma_Boundary_5 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (2.0 * T1)
          and then In_Range (2.0 * T1 + T2)
          and then In_Range (2.0 * T1 + T2 + T3)
          and then Boundary_Tracked (2.0 * T1 + T2 + T3, T1, T2, T3, T4, 5));

   procedure Lemma_Boundary_6 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (3.0 * T1)
          and then In_Range (3.0 * T1 + T2)
          and then In_Range (3.0 * T1 + T2 + T3)
          and then Boundary_Tracked (3.0 * T1 + T2 + T3, T1, T2, T3, T4, 6));

   procedure Lemma_Boundary_7 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (3.0 * T1)
          and then In_Range (2.0 * T2)
          and then In_Range (3.0 * T1 + 2.0 * T2)
          and then In_Range (3.0 * T1 + 2.0 * T2 + T3)
          and then Boundary_Tracked (3.0 * T1 + 2.0 * T2 + T3, T1, T2, T3, T4, 7));

   procedure Lemma_Boundary_8 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (4.0 * T1)
          and then In_Range (2.0 * T2)
          and then In_Range (4.0 * T1 + 2.0 * T2)
          and then In_Range (4.0 * T1 + 2.0 * T2 + T3)
          and then Boundary_Tracked (4.0 * T1 + 2.0 * T2 + T3, T1, T2, T3, T4, 8));

   procedure Lemma_Boundary_9 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (4.0 * T1)
          and then In_Range (2.0 * T2)
          and then In_Range (4.0 * T1 + 2.0 * T2)
          and then In_Range (4.0 * T1 + 2.0 * T2 + T3)
          and then In_Range (4.0 * T1 + 2.0 * T2 + T3 + T4)
          and then Boundary_Tracked (4.0 * T1 + 2.0 * T2 + T3 + T4, T1, T2, T3, T4, 9));

   procedure Lemma_Boundary_10 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (5.0 * T1)
          and then In_Range (2.0 * T2)
          and then In_Range (5.0 * T1 + 2.0 * T2)
          and then In_Range (5.0 * T1 + 2.0 * T2 + T3)
          and then In_Range (5.0 * T1 + 2.0 * T2 + T3 + T4)
          and then Boundary_Tracked (5.0 * T1 + 2.0 * T2 + T3 + T4, T1, T2, T3, T4, 10));

   procedure Lemma_Boundary_11 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (5.0 * T1)
          and then In_Range (3.0 * T2)
          and then In_Range (5.0 * T1 + 3.0 * T2)
          and then In_Range (5.0 * T1 + 3.0 * T2 + T3)
          and then In_Range (5.0 * T1 + 3.0 * T2 + T3 + T4)
          and then Boundary_Tracked (5.0 * T1 + 3.0 * T2 + T3 + T4, T1, T2, T3, T4, 11));

   procedure Lemma_Boundary_12 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (6.0 * T1)
          and then In_Range (3.0 * T2)
          and then In_Range (6.0 * T1 + 3.0 * T2)
          and then In_Range (6.0 * T1 + 3.0 * T2 + T3)
          and then In_Range (6.0 * T1 + 3.0 * T2 + T3 + T4)
          and then Boundary_Tracked (6.0 * T1 + 3.0 * T2 + T3 + T4, T1, T2, T3, T4, 12));

   procedure Lemma_Boundary_13 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (6.0 * T1)
          and then In_Range (3.0 * T2)
          and then In_Range (6.0 * T1 + 3.0 * T2)
          and then In_Range (2.0 * T3)
          and then In_Range (6.0 * T1 + 3.0 * T2 + 2.0 * T3)
          and then In_Range (6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4)
          and then Boundary_Tracked (6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4, T1, T2, T3, T4, 13));

   procedure Lemma_Boundary_14 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (7.0 * T1)
          and then In_Range (3.0 * T2)
          and then In_Range (7.0 * T1 + 3.0 * T2)
          and then In_Range (2.0 * T3)
          and then In_Range (7.0 * T1 + 3.0 * T2 + 2.0 * T3)
          and then In_Range (7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4)
          and then Boundary_Tracked (7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4, T1, T2, T3, T4, 14));

   procedure Lemma_Boundary_15 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (7.0 * T1)
          and then In_Range (4.0 * T2)
          and then In_Range (7.0 * T1 + 4.0 * T2)
          and then In_Range (2.0 * T3)
          and then In_Range (7.0 * T1 + 4.0 * T2 + 2.0 * T3)
          and then In_Range (7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4)
          and then Boundary_Tracked (7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4, T1, T2, T3, T4, 15));

   procedure Lemma_Boundary_16 (T1, T2, T3, T4 : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4)
        then
          In_Range (8.0 * T1)
          and then In_Range (4.0 * T2)
          and then In_Range (8.0 * T1 + 4.0 * T2)
          and then In_Range (2.0 * T3)
          and then In_Range (8.0 * T1 + 4.0 * T2 + 2.0 * T3)
          and then In_Range (8.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4)
          and then Boundary_Tracked (8.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4, T1, T2, T3, T4, 16));

   procedure Lemma_Total (T1, T2, T3, T4, Total : Raw)
   with
     Post =>
       (if Times_OK (T1, T2, T3, T4) and then Total = 8.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4
        then Boundary_Tracked (Total, T1, T2, T3, T4, 16));
   --  What Total_Time returns is tracked as the end of the ramp.

   procedure Lemma_Selected_1 (T1, T2, T3, T4, T, Upper : Raw)
   with
     Pre  => T >= 0.0 and then T <= Upper,
     Post => (if Times_OK (T1, T2, T3, T4) and then Upper = T1 then Selected (T1, T2, T3, T4, T, T, 1));

   procedure Lemma_Selected_2 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4) and then Lower = T1 and then Upper = T1 + T2
        then Selected (T1, T2, T3, T4, T, T - Lower, 2));

   procedure Lemma_Selected_3 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4) and then Lower = T1 + T2 and then Upper = 2.0 * T1 + T2
        then Selected (T1, T2, T3, T4, T, T - Lower, 3));

   procedure Lemma_Selected_4 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4) and then Lower = 2.0 * T1 + T2 and then Upper = 2.0 * T1 + T2 + T3
        then Selected (T1, T2, T3, T4, T, T - Lower, 4));

   procedure Lemma_Selected_5 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4) and then Lower = 2.0 * T1 + T2 + T3 and then Upper = 3.0 * T1 + T2 + T3
        then Selected (T1, T2, T3, T4, T, T - Lower, 5));

   procedure Lemma_Selected_6 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4) and then Lower = 3.0 * T1 + T2 + T3 and then Upper = 3.0 * T1 + 2.0 * T2 + T3
        then Selected (T1, T2, T3, T4, T, T - Lower, 6));

   procedure Lemma_Selected_7 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 3.0 * T1 + 2.0 * T2 + T3
          and then Upper = 4.0 * T1 + 2.0 * T2 + T3
        then Selected (T1, T2, T3, T4, T, T - Lower, 7));

   procedure Lemma_Selected_8 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 4.0 * T1 + 2.0 * T2 + T3
          and then Upper = 4.0 * T1 + 2.0 * T2 + T3 + T4
        then Selected (T1, T2, T3, T4, T, T - Lower, 8));

   procedure Lemma_Selected_9 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 4.0 * T1 + 2.0 * T2 + T3 + T4
          and then Upper = 5.0 * T1 + 2.0 * T2 + T3 + T4
        then Selected (T1, T2, T3, T4, T, T - Lower, 9));

   procedure Lemma_Selected_10 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 5.0 * T1 + 2.0 * T2 + T3 + T4
          and then Upper = 5.0 * T1 + 3.0 * T2 + T3 + T4
        then Selected (T1, T2, T3, T4, T, T - Lower, 10));

   procedure Lemma_Selected_11 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 5.0 * T1 + 3.0 * T2 + T3 + T4
          and then Upper = 6.0 * T1 + 3.0 * T2 + T3 + T4
        then Selected (T1, T2, T3, T4, T, T - Lower, 11));

   procedure Lemma_Selected_12 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 6.0 * T1 + 3.0 * T2 + T3 + T4
          and then Upper = 6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
        then Selected (T1, T2, T3, T4, T, T - Lower, 12));

   procedure Lemma_Selected_13 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
          and then Upper = 7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
        then Selected (T1, T2, T3, T4, T, T - Lower, 13));

   procedure Lemma_Selected_14 (T1, T2, T3, T4, T, Lower, Upper : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Upper,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
          and then Upper = 7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4
        then Selected (T1, T2, T3, T4, T, T - Lower, 14));

   procedure Lemma_Selected_15 (T1, T2, T3, T4, T, Lower, Total : Raw)
   with
     Pre  => T >= 0.0 and then Lower <= T and then T <= Total,
     Post =>
       (if Times_OK (T1, T2, T3, T4)
          and then Lower = 7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4
          and then Boundary_Tracked (Total, T1, T2, T3, T4, 16)
        then Selected (T1, T2, T3, T4, T, T - Lower, 15));
end Prunt.Motion_Planner.Trajectory.Stage_Rounding.Selection;
