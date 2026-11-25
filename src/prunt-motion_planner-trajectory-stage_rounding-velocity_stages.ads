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

--  The stages of Velocity_At_Time: one lemma for each stage of Velocity_At_Stage of
--  Prunt.Motion_Planner.Trajectory.Profiles, which takes what is tracked of the value at the end of the stage
--  before to what is tracked of the stage's own value. Each postcondition names the expression which the
--  stage returns, as the code writes it, with Prev for the recursive call.
--
--  The lemmas were written by a script from the text of the nested function. Nothing rests on the script: a
--  lemma which does not match its stage fails the proof of that stage in Profiles.

package Prunt.Motion_Planner.Trajectory.Stage_Rounding.Velocity_Stages
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   procedure Lemma_Stage_1 (T1, T2, T3, T4, Cm, Vs, DT : Raw)
   with
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then Velocity_Tracked (Vs + Cm * (DT**2)**2 / 24.0, T1, T2, T3, T4, Cm, Vs, DT, 1));

   procedure Lemma_Stage_2 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T1)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T1, 1)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev + Cm * DT * T1 * (2.0 * DT**2 + 3.0 * DT * T1 + 2.0 * T1**2) / 12.0, T1, T2, T3, T4, Cm, Vs, DT, 2));

   procedure Lemma_Stage_3 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T2)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T2, 2)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * (-DT**3 + 4.0 * DT**2 * T1 + 6.0 * DT * T1 * (T1 + 2.0 * T2)
                  + 4.0 * T1 * (T1**2 + 3.0 * T1 * T2 + 3.0 * T2**2))
               / 24.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             3));

   procedure Lemma_Stage_4 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T1)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T1, 3)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev + Cm * DT * T1 * (DT * (T1 + T2) + 2.0 * T1**2 + 3.0 * T1 * T2 + T2**2) / 2.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             4));

   procedure Lemma_Stage_5 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T3)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T3, 4)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * (-DT**3 + 12.0 * DT * T1 * (T1 + T2)
                  + 12.0 * T1 * (2.0 * T1**2 + 3.0 * T1 * T2 + 2.0 * T1 * T3 + T2**2 + 2.0 * T2 * T3))
               / 24.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             5));

   procedure Lemma_Stage_6 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T1)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T1, 5)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * T1
               * (-2.0 * DT**2 + 3.0 * DT * (T1 + 2.0 * T2) + 22.0 * T1**2 + 30.0 * T1 * T2 + 12.0 * T1 * T3
                  + 6.0 * T2**2
                  + 12.0 * T2 * T3)
               / 12.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             6));

   procedure Lemma_Stage_7 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T2)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T2, 6)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * (DT**3 - 4.0 * DT**2 * T1 + 6.0 * DT * T1**2
                  + 4.0 * T1 * (11.0 * T1**2 + 18.0 * T1 * T2 + 6.0 * T1 * T3 + 6.0 * T2**2 + 6.0 * T2 * T3))
               / 24.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             7));

   procedure Lemma_Stage_8 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T1)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T1, 7)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev + Cm * DT * T1 * (2.0 * T1**2 + 3.0 * T1 * T2 + T1 * T3 + T2**2 + T2 * T3),
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             8));

   procedure Lemma_Stage_9 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T4)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T4, 8)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev + Cm * DT * (-DT**3 + 24.0 * T1 * (2.0 * T1**2 + 3.0 * T1 * T2 + T1 * T3 + T2**2 + T2 * T3)) / 24.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             9));

   procedure Lemma_Stage_10 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T1)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T1, 9)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * T1
               * (-2.0 * DT**2 - 3.0 * DT * T1 + 22.0 * T1**2 + 36.0 * T1 * T2 + 12.0 * T1 * T3 + 12.0 * T2**2
                  + 12.0 * T2 * T3)
               / 12.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             10));

   procedure Lemma_Stage_11 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T2)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T2, 10)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * (DT**3 - 4.0 * DT**2 * T1 - 6.0 * DT * T1 * (T1 + 2.0 * T2)
                  + 4.0 * T1 * (11.0 * T1**2 + 15.0 * T1 * T2 + 6.0 * T1 * T3 + 3.0 * T2**2 + 6.0 * T2 * T3))
               / 24.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             11));

   procedure Lemma_Stage_12 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T1)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T1, 11)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * T1
               * (-DT * (T1 + T2) + 2.0 * T1**2 + 3.0 * T1 * T2 + 2.0 * T1 * T3 + T2**2 + 2.0 * T2 * T3)
               / 2.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             12));

   procedure Lemma_Stage_13 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T3)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T3, 12)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * (DT**3 - 12.0 * DT * T1 * (T1 + T2) + 12.0 * T1 * (2.0 * T1**2 + 3.0 * T1 * T2 + T2**2))
               / 24.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             13));

   procedure Lemma_Stage_14 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T1)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T1, 13)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev
             + Cm
               * DT
               * T1
               * (2.0 * DT**2 - 3.0 * DT * (T1 + 2.0 * T2) + 2.0 * T1**2 + 6.0 * T1 * T2 + 6.0 * T2**2)
               / 12.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             14));

   procedure Lemma_Stage_15 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, T2)
        then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, T2, 14)),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT)
        then
          Velocity_Tracked
            (Prev + Cm * DT * (-DT**3 + 4.0 * DT**2 * T1 - 6.0 * DT * T1**2 + 4.0 * T1**3) / 24.0,
             T1,
             T2,
             T3,
             T4,
             Cm,
             Vs,
             DT,
             15));
end Prunt.Motion_Planner.Trajectory.Stage_Rounding.Velocity_Stages;
