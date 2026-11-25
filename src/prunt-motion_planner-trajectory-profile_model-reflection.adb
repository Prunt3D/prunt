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

pragma Style_Checks ("-s");
--  Lemmas are declared by their bodies, where they are proved: a separate declaration would only repeat them.
pragma Warnings ("F");
--  A lemma can take a parameter only for its contract, which is not compiled.

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

with Prunt.Motion_Planner.Trajectory.Profile_Model.Derivatives;
use Prunt.Motion_Planner.Trajectory.Profile_Model.Derivatives;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;
use Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;

package body Prunt.Motion_Planner.Trajectory.Profile_Model.Reflection
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  The starting velocity
   ------------------------------------------------------------------------------------------------------------------

   function Is_Shifted (X, Y : State; Sign, Vs, T : Real) return Boolean
   is (X.Snap = Sign * Y.Snap
       and then X.Jerk = Sign * Y.Jerk
       and then X.Accel = Sign * Y.Accel
       and then X.Vel = Vs + Sign * Y.Vel
       and then X.Dist = Vs * T + Sign * Y.Dist);
   --  X is the state Y of a ramp from rest, at the time T, with the sign Sign and the velocity Vs added from the
   --  start.

   procedure Lemma_Shifted (X, Y : State; Crackle, DT, Sign, Vs, T : Real)
   with
     Pre  => Is_Shifted (X, Y, Sign, Vs, T),
     Post => Is_Shifted (Advance (X, Sign * Crackle, DT), Advance (Y, Crackle, DT), Sign, Vs, T + DT)
   is
   begin
      null;
   end Lemma_Shifted;
   --  It stays so through a time of constant crackle, of that sign for X.

   procedure Lemma_Same_Stage (R, Rest : Ramp; Sign : Real; Stage : Stage_Index)
   with
     Pre  => Is_From_Rest (R, Rest, Sign),
     Post =>
       Stage_Time (Rest, Stage) = Stage_Time (R, Stage)
       and then Boundary_Time (Rest, Stage) = Boundary_Time (R, Stage)
       and then Boundary_Time (Rest, Stage + 1) = Boundary_Time (R, Stage + 1)
       and then Boundary_Time (R, Stage + 1) = Boundary_Time (R, Stage) + Stage_Time (R, Stage)
       and then Stage_Crackle (R, Stage) = Sign * Stage_Crackle (Rest, Stage)
   is
   begin
      if Sign = 1.0 then
         pragma Assert (R.C = Rest.C);
      else
         pragma Assert (R.C = 0.0 - Rest.C);
      end if;
   end Lemma_Same_Stage;
   --  The stages of the two ramps last as long, and their crackles differ by the sign.

   procedure Lemma_Start_Shifted (R, Rest : Ramp; Sign : Real; Boundary : Boundary_Index)
   with
     Pre                => Is_From_Rest (R, Rest, Sign),
     Post               =>
       Is_Shifted (Start_State (R, Boundary), Start_State (Rest, Boundary), Sign, R.Vs, Boundary_Time (R, Boundary)),
     Subprogram_Variant => (Decreases => Boundary)
   is
   begin
      if Boundary > 1 then
         Lemma_Start_Shifted (R, Rest, Sign, Boundary - 1);
         Lemma_Same_Stage (R, Rest, Sign, Boundary - 1);
         Lemma_Shifted
           (Start_State (R, Boundary - 1),
            Start_State (Rest, Boundary - 1),
            Stage_Crackle (Rest, Boundary - 1),
            Stage_Time (R, Boundary - 1),
            Sign,
            R.Vs,
            Boundary_Time (R, Boundary - 1));
      else
         pragma Assert (Sign * 0.0 = 0.0);
      end if;
   end Lemma_Start_Shifted;

   procedure Lemma_From_Rest (R, Rest : Ramp; Sign : Real; Stage : Stage_Index; DT : Real) is
   begin
      Lemma_Start_Shifted (R, Rest, Sign, Stage);
      Lemma_Same_Stage (R, Rest, Sign, Stage);
      Lemma_Shifted
        (Start_State (R, Stage),
         Start_State (Rest, Stage),
         Stage_Crackle (Rest, Stage),
         DT,
         Sign,
         R.Vs,
         Boundary_Time (R, Stage));
      if Sign = 1.0 then
         pragma Assert (Velocity_Gain (R) = Velocity_Gain (Rest));
      else
         pragma Assert (Velocity_Gain (R) = 0.0 - Velocity_Gain (Rest));
      end if;
   end Lemma_From_Rest;

   ------------------------------------------------------------------------------------------------------------------
   --  A ramp backwards
   ------------------------------------------------------------------------------------------------------------------

   function Reflects (Y, X : State; K, W, T : Real) return Boolean
   is (Y.Snap = X.Snap
       and then Y.Jerk = 0.0 - X.Jerk
       and then Y.Accel = X.Accel
       and then Y.Vel = K - X.Vel
       and then Y.Dist = X.Dist + W - K * T);
   --  Y is the state X at the time T, reflected: for a ramp whose starting and final velocities add up to K and
   --  whose travel is W, the state as long before the end as T is after the start.

   procedure Lemma_Reversed (X, Y : State; Crackle, DT, K, W, T : Real)
   with
     Pre  => Reflects (Y, X, K, W, T),
     Post => Reflects (Advance (Y, 0.0 - Crackle, 0.0 - DT), Advance (X, Crackle, DT), K, W, T + DT)
   is
   begin
      null;
   end Lemma_Reversed;
   --  Going back from the reflected state through the opposite crackle reflects going on from the state.

   function Same (A, B : State) return Boolean
   is (A.Snap = B.Snap
       and then A.Jerk = B.Jerk
       and then A.Accel = B.Accel
       and then A.Vel = B.Vel
       and then A.Dist = B.Dist);
   --  Two states are the same, quantity by quantity.

   procedure Lemma_Same_Advance (A, B : State; Crackle, DT : Real)
   with Pre => Same (A, B), Post => Same (Advance (A, Crackle, DT), Advance (B, Crackle, DT))
   is
   begin
      null;
   end Lemma_Same_Advance;

   procedure Lemma_Same_Time (X : State; Crackle, A, B : Real)
   with Pre => A = B, Post => Same (Advance (X, Crackle, A), Advance (X, Crackle, B))
   is
   begin
      null;
   end Lemma_Same_Time;

   procedure Lemma_Reflects_Same (Y1, Y2, X1, X2 : State; K, W, T1, T2 : Real)
   with
     Pre  => Reflects (Y1, X1, K, W, T1) and then Same (Y1, Y2) and then Same (X1, X2) and then T1 = T2,
     Post => Reflects (Y2, X2, K, W, T2)
   is
   begin
      null;
   end Lemma_Reflects_Same;

   procedure Lemma_Group (X : State; Crackle, A, B : Real)
   with Post => Same (Advance (Advance (X, Crackle, A), Crackle, B), Advance (X, Crackle, A + B))
   is
   begin
      null;
   end Lemma_Group;
   --  Two times of the same crackle, one after the other, are their sum.

   procedure Lemma_Still (X : State; Crackle : Real) with Post => Same (Advance (X, Crackle, 0.0), X) is
   begin
      null;
   end Lemma_Still;
   --  No time changes nothing.

   procedure Lemma_Next (R : Ramp; Stage : Stage_Index)
   with
     Post =>
       Same
         (Start_State (R, Stage + 1),
          Advance (Start_State (R, Stage), Stage_Crackle (R, Stage), Stage_Time (R, Stage)))
   is
   begin
      null;
   end Lemma_Next;
   --  The state at the end of a stage is the state at its start, taken through the stage.

   procedure Lemma_Mirror_Stage (R : Ramp; Stage : Stage_Index)
   with
     Post =>
       Stage_Time (R, Mirror (Stage)) = Stage_Time (R, Stage)
       and then Stage_Crackle (R, Mirror (Stage)) = 0.0 - Stage_Crackle (R, Stage)
       and then Boundary_Time (R, Mirror (Stage) + 1) = Total_Time (R) - Boundary_Time (R, Stage)
       and then Boundary_Time (R, Mirror (Stage)) = Total_Time (R) - Boundary_Time (R, Stage) - Stage_Time (R, Stage)
   is
   begin
      case Stage is
         when 1 | 2 | 3 | 4 | 5      =>
            null;

         when 6 | 7 | 8 | 9 | 10     =>
            null;

         when 11 | 12 | 13 | 14 | 15 =>
            null;
      end case;
   end Lemma_Mirror_Stage;
   --  The mirrored stage is as long, has the opposite crackle, and ends as long before the end of the ramp as the
   --  stage starts after its start.

   procedure Lemma_Back (R : Ramp; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Reflects
         (Start_State (R, Mirror (Stage) + 1),
          Start_State (R, Stage),
          Speed_Sum (R),
          Travel (R),
          Boundary_Time (R, Stage)),
     Post =>
       Reflects
         (Advance (Start_State (R, Mirror (Stage)), 0.0 - Stage_Crackle (R, Stage), Stage_Time (R, Stage) - DT),
          Advance (Start_State (R, Stage), Stage_Crackle (R, Stage), DT),
          Speed_Sum (R),
          Travel (R),
          Boundary_Time (R, Stage) + DT)
   is
      Crackle : constant Real := Stage_Crackle (R, Stage);
      Len     : constant Real := Stage_Time (R, Stage);
      X       : constant State := Start_State (R, Stage);
      Y_Start : constant State := Start_State (R, Mirror (Stage));
      Y_End   : constant State := Start_State (R, Mirror (Stage) + 1);
      Y_Whole : constant State := Advance (Y_Start, 0.0 - Crackle, Len);
   begin
      Lemma_Mirror_Stage (R, Stage);
      Lemma_Next (R, Mirror (Stage));
      pragma Assert (Stage_Crackle (R, Mirror (Stage)) = 0.0 - Crackle);
      pragma Assert (Stage_Time (R, Mirror (Stage)) = Len);
      pragma Assert (Same (Y_End, Y_Whole));
      Lemma_Reversed (X, Y_End, Crackle, DT, Speed_Sum (R), Travel (R), Boundary_Time (R, Stage));
      Lemma_Same_Advance (Y_End, Y_Whole, 0.0 - Crackle, 0.0 - DT);
      Lemma_Group (Y_Start, 0.0 - Crackle, Len, 0.0 - DT);
      Lemma_Same_Time (Y_Start, 0.0 - Crackle, Len + (0.0 - DT), Len - DT);
      pragma Assert (Same (Advance (Y_End, 0.0 - Crackle, 0.0 - DT), Advance (Y_Start, 0.0 - Crackle, Len - DT)));
      Lemma_Reflects_Same
        (Advance (Y_End, 0.0 - Crackle, 0.0 - DT),
         Advance (Y_Start, 0.0 - Crackle, Len - DT),
         Advance (X, Crackle, DT),
         Advance (X, Crackle, DT),
         Speed_Sum (R),
         Travel (R),
         Boundary_Time (R, Stage) + DT,
         Boundary_Time (R, Stage) + DT);
   end Lemma_Back;
   --  If the start of a stage and the end of the mirrored stage reflect each other, so do the time DT into the
   --  stage and the time as long before the end of the mirrored stage.

   procedure Lemma_Reflected_Start (R : Ramp; Boundary : Boundary_Index)
   with
     Post               =>
       Reflects
         (Start_State (R, 17 - Boundary),
          Start_State (R, Boundary),
          Speed_Sum (R),
          Travel (R),
          Boundary_Time (R, Boundary)),
     Subprogram_Variant => (Decreases => Boundary)
   is
   begin
      if Boundary = 1 then
         Lemma_Ends_At_Rest (R);
         Lemma_End (R);
      else
         declare
            Stage   : constant Stage_Index := Boundary - 1;
            Crackle : constant Real := Stage_Crackle (R, Stage);
            Len     : constant Real := Stage_Time (R, Stage);
            X       : constant State := Start_State (R, Stage);
            Y_Start : constant State := Start_State (R, Mirror (Stage));
         begin
            Lemma_Reflected_Start (R, Stage);
            pragma Assert (17 - Stage = Mirror (Stage) + 1);
            pragma Assert (17 - Boundary = Mirror (Stage));
            Lemma_Back (R, Stage, Len);
            Lemma_Same_Time (Y_Start, 0.0 - Crackle, Len - Len, 0.0);
            Lemma_Still (Y_Start, 0.0 - Crackle);
            Lemma_Next (R, Stage);
            pragma Assert (Boundary_Time (R, Boundary) = Boundary_Time (R, Stage) + Len);
            pragma Assert (Same (Advance (Y_Start, 0.0 - Crackle, Len - Len), Y_Start));
            pragma Assert (Same (Advance (X, Crackle, Len), Start_State (R, Boundary)));
            Lemma_Reflects_Same
              (Advance (Y_Start, 0.0 - Crackle, Len - Len),
               Y_Start,
               Advance (X, Crackle, Len),
               Start_State (R, Boundary),
               Speed_Sum (R),
               Travel (R),
               Boundary_Time (R, Stage) + Len,
               Boundary_Time (R, Boundary));
         end;
      end if;
   end Lemma_Reflected_Start;
   --  The start of a stage and the end of the mirrored stage reflect each other, from the two ends of the ramp
   --  inwards.

   procedure Lemma_Reflected (R : Ramp; Stage : Stage_Index; DT : Real) is
   begin
      Lemma_Reflected_Start (R, Stage);
      Lemma_Mirror_Stage (R, Stage);
      pragma Assert (17 - Stage = Mirror (Stage) + 1);
      Lemma_Back (R, Stage, DT);
      pragma Assert (Stage_Crackle (R, Mirror (Stage)) = 0.0 - Stage_Crackle (R, Stage));
   end Lemma_Reflected;

end Prunt.Motion_Planner.Trajectory.Profile_Model.Reflection;
