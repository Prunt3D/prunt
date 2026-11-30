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

with Ada.Numerics.Generic_Elementary_Functions;
with Prunt.Motion_Planner.Trajectory.Profiles; use Prunt.Motion_Planner.Trajectory.Profiles;
with Prunt.Motion_Planner.Trajectory.Solvers; use Prunt.Motion_Planner.Trajectory.Solvers;
with Trendy_Test; use Trendy_Test;

package body Prunt.Motion_Planner.Test is

   pragma Extensions_Allowed (On);

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   procedure Check_Profile_For_Distance
     (Start_Vel   : Velocity;
      Distance    : Length;
      Max_Accel   : Acceleration;
      Max_Jerk    : Jerk;
      Max_Snap    : Snap;
      Max_Crackle : Crackle;
      Region      : Constraint_Region;
      Index       : Integer;
      Name        : String;
      T           : in out Trendy_Test.Operation'Class)
   is
      Result : constant Internal_Profile_Result :=
        Optimal_Profile_For_Distance_Internal (Start_Vel, Distance, Max_Accel, Max_Jerk, Max_Snap, Max_Crackle);
   begin
      T.Assert (Result.Region = Region, Name & ": Incorrect region");
      T.Assert (Result.Index = Index, Name & ": Incorrect index");
      T.Assert ((for all Phase_Time of Result.Profile => Phase_Time >= 0.0 * s), Name & ": Negative phase time");

      for I in 0 .. N_Kinematic_Check_Steps loop
         T_Val         : constant Time :=
           Dimensionless (I) / Dimensionless (N_Kinematic_Check_Steps) * Total_Time (Result.Profile);
         Step_Velocity : constant Velocity := Velocity_At_Time (Result.Profile, T_Val, Max_Crackle, Start_Vel);
         Step_Accel    : constant Acceleration := Acceleration_At_Time (Result.Profile, T_Val, Max_Crackle);
         Step_Jerk     : constant Jerk := Jerk_At_Time (Result.Profile, T_Val, Max_Crackle);
         Step_Snap     : constant Snap := Snap_At_Time (Result.Profile, T_Val, Max_Crackle);
         Step_Crackle  : constant Crackle := Crackle_At_Time (Result.Profile, T_Val, Max_Crackle);

         T.Assert
           (abs Step_Velocity > -Tolerance_Epsilon * mm / s,
            Name & ": Negative velocity at " & T_Val'Image & " (" & Step_Velocity'Image & ")");
         T.Assert
           (abs Step_Accel <= Max_Accel + Max_Accel * Tolerance_Epsilon,
            Name & ": Max acceleration exceeded at " & T_Val'Image & " (" & Step_Accel'Image & ")");
         T.Assert
           (abs Step_Jerk <= Max_Jerk + Max_Jerk * Tolerance_Epsilon,
            Name & ": Max jerk exceeded at " & T_Val'Image & " (" & Step_Jerk'Image & ")");
         T.Assert
           (abs Step_Snap <= Max_Snap + Max_Snap * Tolerance_Epsilon,
            Name & ": Max snap exceeded at " & T_Val'Image & " (" & Step_Snap'Image & ")");
         T.Assert
           (abs Step_Crackle <= Max_Crackle + Max_Crackle * Tolerance_Epsilon,
            Name & ": Max crackle exceeded at " & T_Val'Image & " (" & Step_Crackle'Image & ")");
      end loop;

      End_Distance : constant Length :=
        Distance_At_Time (Result.Profile, Total_Time (Result.Profile), Max_Crackle, Start_Vel);

      T.Assert
        (abs (End_Distance - Distance) <= abs Distance * Tolerance_Epsilon,
         Name & ": Incorrect end distance " & End_Distance'Image & " vs " & Distance'Image);
   end Check_Profile_For_Distance;

   procedure Check_Profile_For_Delta_V
     (Delta_V     : Velocity;
      Max_Accel   : Acceleration;
      Max_Jerk    : Jerk;
      Max_Snap    : Snap;
      Max_Crackle : Crackle;
      Region      : Constraint_Region;
      Index       : Integer;
      Name        : String;
      T           : in out Trendy_Test.Operation'Class;
      Tie_Index   : Integer := 0)
   is
      Result : constant Internal_Profile_Result :=
        Optimal_Profile_For_Delta_V_Internal (Delta_V, Max_Accel, Max_Jerk, Max_Snap, Max_Crackle);
   begin
      T.Assert (Result.Region = Region, Name & ": Incorrect region");
      T.Assert (Result.Index = Index or else Result.Index = Tie_Index, Name & ": Incorrect index");
      T.Assert ((for all Phase_Time of Result.Profile => Phase_Time >= 0.0 * s), Name & ": Negative phase time");

      for I in 0 .. N_Kinematic_Check_Steps loop
         T_Val         : constant Time :=
           Dimensionless (I) / Dimensionless (N_Kinematic_Check_Steps) * Total_Time (Result.Profile);
         Step_Velocity : constant Velocity := Velocity_At_Time (Result.Profile, T_Val, Max_Crackle, 0.0 * mm / s);
         Step_Accel    : constant Acceleration := Acceleration_At_Time (Result.Profile, T_Val, Max_Crackle);
         Step_Jerk     : constant Jerk := Jerk_At_Time (Result.Profile, T_Val, Max_Crackle);
         Step_Snap     : constant Snap := Snap_At_Time (Result.Profile, T_Val, Max_Crackle);
         Step_Crackle  : constant Crackle := Crackle_At_Time (Result.Profile, T_Val, Max_Crackle);

         T.Assert
           (abs Step_Velocity <= Delta_V + Delta_V * Tolerance_Epsilon,
            Name & ": Max velocity exceeded at " & T_Val'Image & " (" & Step_Velocity'Image & ")");
         T.Assert
           (abs Step_Velocity > -Tolerance_Epsilon * mm / s,
            Name & ": Negative velocity at " & T_Val'Image & " (" & Step_Velocity'Image & ")");
         T.Assert
           (abs Step_Accel <= Max_Accel + Max_Accel * Tolerance_Epsilon,
            Name & ": Max acceleration exceeded at " & T_Val'Image & " (" & Step_Accel'Image & ")");
         T.Assert
           (abs Step_Jerk <= Max_Jerk + Max_Jerk * Tolerance_Epsilon,
            Name & ": Max jerk exceeded at " & T_Val'Image & " (" & Step_Jerk'Image & ")");
         T.Assert
           (abs Step_Snap <= Max_Snap + Max_Snap * Tolerance_Epsilon,
            Name & ": Max snap exceeded at " & T_Val'Image & " (" & Step_Snap'Image & ")");
         T.Assert
           (abs Step_Crackle <= Max_Crackle + Max_Crackle * Tolerance_Epsilon,
            Name & ": Max crackle exceeded at " & T_Val'Image & " (" & Step_Crackle'Image & ")");
      end loop;

      End_Velocity : constant Velocity :=
        Velocity_At_Time (Result.Profile, Total_Time (Result.Profile), Max_Crackle, 0.0 * mm / s);

      T.Assert
        (abs (End_Velocity - Delta_V) <= abs Delta_V * Tolerance_Epsilon,
         Name & ": Incorrect end velocity delta " & End_Velocity'Image & " vs " & Delta_V'Image);
   end Check_Profile_For_Delta_V;

   procedure Test_Distance_At_Time_Phases (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      Profile : constant Feedrate_Profile :=
        (Accel => [Sm / Cm, Jm / Sm - Sm / Cm, Am / Jm - Jm / Sm - Sm / Cm, 0.0 * s],
         Coast => 1.0 * s,
         Decel => [Sm / Cm, Jm / Sm - Sm / Cm, Am / Jm - Jm / Sm - Sm / Cm, 0.0 * s]);

      Dist_Accel : Length;
      Dist_Coast : Length;

      Dist_Accel := Distance_At_Time (Profile, 0.5 * Total_Time (Profile.Accel), Cm, Vs);
      T.Assert (Dist_Accel > 0.0 * mm, "Distance in Accel should be positive");

      Dist_Coast := Distance_At_Time (Profile, Total_Time (Profile.Accel) + 0.5 * Profile.Coast, Cm, Vs);
      T.Assert
        (Dist_Coast > Distance_At_Time (Profile.Accel, Total_Time (Profile.Accel), Cm, Vs),
         "Distance in Coast should be > Accel distance");
   end Test_Distance_At_Time_Phases;

   procedure Test_Distance_At_Time_Is_Monotone (T : in out Trendy_Test.Operation'Class) is
      --  The distance is evaluated at adjacent machine numbers of time around every stage boundary and at times
      --  inside the stages. It must never decrease, and a prepared ramp must give the same distance to the last bit.
      --  The distance of a ramp which slows down must also be that of the same ramp evaluated forwards.

      Steps : constant := 40;
      --  How many machine numbers on each side of a time are evaluated.

      type Boundary_Times is array (0 .. 15) of Time;

      function Boundaries (Times : Feedrate_Profile_Times) return Boundary_Times is
         T1 : constant Time := Times (1);
         T2 : constant Time := Times (2);
         T3 : constant Time := Times (3);
         T4 : constant Time := Times (4);
      begin
         return
           [0  => 0.0 * s,
            1  => T1,
            2  => T1 + T2,
            3  => 2.0 * T1 + T2,
            4  => 2.0 * T1 + T2 + T3,
            5  => 3.0 * T1 + T2 + T3,
            6  => 3.0 * T1 + 2.0 * T2 + T3,
            7  => 4.0 * T1 + 2.0 * T2 + T3,
            8  => 4.0 * T1 + 2.0 * T2 + T3 + T4,
            9  => 5.0 * T1 + 2.0 * T2 + T3 + T4,
            10 => 5.0 * T1 + 3.0 * T2 + T3 + T4,
            11 => 6.0 * T1 + 3.0 * T2 + T3 + T4,
            12 => 6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4,
            13 => 7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4,
            14 => 7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4,
            15 => Total_Time (Times)];
      end Boundaries;

      generic
         with function Distance (At_Time : Time) return Length;
         with function Same_Distance (At_Time : Time) return Length;
         Total : Time;
         Name : String;
      procedure Walk_Around (Centre : Time);
      --  Compares Distance at the machine numbers around Centre with the one before, and with Same_Distance.

      procedure Walk_Around (Centre : Time) is
         At_Time     : Time := Time'Min (Time'Max (Centre, 0.0 * s), Total);
         Previous    : Length := 0.0 * mm;
         Have        : Boolean := False;
         Decreases   : Natural := 0;
         Differences : Natural := 0;
      begin
         for I in 1 .. Steps loop
            exit when At_Time <= 0.0 * s;
            At_Time := Time'Pred (At_Time);
         end loop;
         for I in 1 .. 2 * Steps + 1 loop
            exit when At_Time > Total;
            declare
               D : constant Length := Distance (At_Time);
            begin
               if Have and then D < Previous then
                  Decreases := @ + 1;
               end if;
               if Same_Distance (At_Time) /= D then
                  Differences := @ + 1;
               end if;
               Previous := D;
               Have := True;
            end;
            At_Time := Time'Succ (At_Time);
         end loop;
         T.Assert (Decreases = 0, Name & ": the distance decreases around " & Centre'Image);
         T.Assert (Differences = 0, Name & ": the prepared distance differs around " & Centre'Image);
      end Walk_Around;

      procedure Check_Values (Name : String; Times : Feedrate_Profile_Times; Cm : Crackle; Start_Vel : Velocity) is
         --  The distance of a ramp which slows down, against the same ramp evaluated forwards: what it would cover
         --  at its starting speed less the distance of the ramp which speeds up from rest. Monotonicity and equal
         --  prepared values say nothing about whether the values are right.
         Total     : constant Time := Total_Time (Times);
         Tolerance : constant Length := 1.0E-12 * (abs Start_Vel * Total);
         Wrong     : Natural := 0;
      begin
         for I in 0 .. 64 loop
            declare
               At_Time : constant Time := Dimensionless (I) / 64.0 * Total;
               Forward : constant Length :=
                 Start_Vel * At_Time - Distance_At_Time (Times, At_Time, abs Cm, 0.0 * mm / s);
            begin
               if not (abs (Distance_At_Time (Times, At_Time, Cm, Start_Vel) - Forward) <= Tolerance) then
                  Wrong := @ + 1;
               end if;
            end;
         end loop;
         T.Assert
           (Wrong = 0, Name & ": the distance is not that of the forward evaluation at" & Wrong'Image & " times");
      end Check_Values;

      procedure Check_Ramp (Name : String; Times : Feedrate_Profile_Times; Cm : Crackle; Start_Vel : Velocity) is
         Ramp : constant Prepared_Ramp := Prepare (Times, Cm, Start_Vel);

         function Distance (At_Time : Time) return Length
         is (Distance_At_Time (Times, At_Time, Cm, Start_Vel));

         function Same_Distance (At_Time : Time) return Length
         is (Distance_At_Time (Ramp, At_Time));

         procedure Walk is new Walk_Around (Distance, Same_Distance, Total_Time (Times), Name);
      begin
         T.Assert (Distance (0.0 * s) = 0.0 * mm, Name & ": the distance does not start at zero");
         for Centre of Boundaries (Times) loop
            Walk (Centre);
         end loop;
         for I in 1 .. 15 loop
            Walk (Dimensionless (I) / 16.0 * Total_Time (Times));
         end loop;
         if Cm < 0.0 * mm / s**5 then
            Check_Values (Name, Times, Cm, Start_Vel);
         end if;
      end Check_Ramp;

      procedure Check_Both (Name : String; Times : Feedrate_Profile_Times; Cm : Crackle) is
      begin
         Check_Ramp (Name & " from rest", Times, Cm, 0.0 * mm / s);
         Check_Ramp (Name & " from a speed", Times, Cm, 12.5 * mm / s);
         Check_Ramp (Name & " to rest", Times, -Cm, Fast_Velocity_At_Max_Time (Times, Cm, 0.0 * mm / s));
         Check_Ramp (Name & " to a speed", Times, -Cm, Fast_Velocity_At_Max_Time (Times, Cm, 3.0 * mm / s));
      end Check_Both;

      procedure Check_Just_Below_Rest (Name : String; Times : Feedrate_Profile_Times; Cm : Crackle) is
         --  A ramp which sheds a few units in the last place more speed than it starts with. It is evaluated as
         --  ending at rest, so everything which holds for a ramp to rest holds for it.
         Start_Vel : constant Velocity := (1.0 - 2.0**(-50)) * Fast_Velocity_At_Max_Time (Times, Cm, 0.0 * mm / s);
      begin
         T.Assert
           (Fast_Velocity_At_Max_Time (Times, -Cm, Start_Vel) < 0.0 * mm / s,
            Name & ": the final speed is not below zero");
         Check_Ramp (Name, Times, -Cm, Start_Vel);
      end Check_Just_Below_Rest;

      procedure Check_Just_Past_Rest (Name : String; Times : Feedrate_Profile_Times; Cm : Crackle) is
         --  A ramp which sheds 2**-21 of its starting speed more than it starts with, far more than rounding leaves.
         --  It turns back a little, so it must be evaluated forwards. Taken for a ramp to rest, it would cover about
         --  2**-21 of its starting speed times its time too much.
         Start_Vel : constant Velocity := (1.0 - 2.0**(-21)) * Fast_Velocity_At_Max_Time (Times, Cm, 0.0 * mm / s);
      begin
         T.Assert
           (Fast_Velocity_At_Max_Time (Times, -Cm, Start_Vel) < 0.0 * mm / s,
            Name & ": the final speed is not below zero");
         Check_Values (Name, Times, -Cm, Start_Vel);
      end Check_Just_Past_Rest;

      procedure Check_Turns_Back (Name : String; Times : Feedrate_Profile_Times; Cm : Crackle) is
         --  A ramp which slows down from a quarter of the speed it sheds. It turns back and ends behind its start,
         --  so its distance is not monotone, but it is still the forward evaluation and the same when prepared.
         Start_Vel : constant Velocity := 0.25 * Fast_Velocity_At_Max_Time (Times, Cm, 0.0 * mm / s);
         Ramp      : constant Prepared_Ramp := Prepare (Times, -Cm, Start_Vel);
         Total     : constant Time := Total_Time (Times);
         Differ    : Natural := 0;
      begin
         T.Assert
           (Distance_At_Time (Times, Total, -Cm, Start_Vel) < 0.0 * mm,
            Name & ": the ramp does not end behind its start");
         Check_Values (Name, Times, -Cm, Start_Vel);
         for I in 0 .. 64 loop
            declare
               At_Time : constant Time := Dimensionless (I) / 64.0 * Total;
            begin
               if Distance_At_Time (Ramp, At_Time) /= Distance_At_Time (Times, At_Time, -Cm, Start_Vel) then
                  Differ := @ + 1;
               end if;
            end;
         end loop;
         T.Assert (Differ = 0, Name & ": the prepared distance differs at" & Differ'Image & " times");
      end Check_Turns_Back;

      procedure Check_Profile (Name : String; Profile : Feedrate_Profile; Cm : Crackle; Start_Vel : Velocity) is
         Accel_Time : constant Time := Total_Time (Profile.Accel);

         function Distance (At_Time : Time) return Length
         is (Distance_At_Time (Profile, At_Time, Cm, Start_Vel));

         Accel_Ramp : constant Prepared_Ramp := Prepare (Profile.Accel, Cm, Start_Vel);
         Mid_Vel    : constant Velocity := Velocity_At_Time (Profile.Accel, Accel_Time, Cm, Start_Vel);
         Decel_Ramp : constant Prepared_Ramp := Prepare (Profile.Decel, -Cm, Mid_Vel);
         Accel_Dist : constant Length := Distance_At_Time (Accel_Ramp, Accel_Time);

         function Prepared_Distance (At_Time : Time) return Length
         is (if At_Time <= Accel_Time
             then Distance_At_Time (Accel_Ramp, At_Time)
             elsif At_Time < Accel_Time + Profile.Coast
             then Accel_Dist + Mid_Vel * (At_Time - Accel_Time)
             else
               Accel_Dist
               + Mid_Vel * Profile.Coast
               + Distance_At_Time
                   (Decel_Ramp, Time'Min (At_Time - (Accel_Time + Profile.Coast), Total_Time (Profile.Decel))));
         --  The profile's distance as Distance_At_Time composes it, from prepared ramps.

         procedure Walk is new Walk_Around (Distance, Prepared_Distance, Total_Time (Profile), Name);
      begin
         T.Assert (Distance (0.0 * s) = 0.0 * mm, Name & ": the distance does not start at zero");
         for Centre of Boundaries (Profile.Accel) loop
            Walk (Centre);
         end loop;
         Walk (Accel_Time + 0.5 * Profile.Coast);
         for Centre of Boundaries (Profile.Decel) loop
            Walk (Accel_Time + Profile.Coast + Centre);
         end loop;
         Walk (Total_Time (Profile));
      end Check_Profile;

      Typical : constant Feedrate_Profile_Times :=
        Optimal_Profile_For_Delta_V
          (150.0 * mm / s, 2.0E4 * mm / s**2, 2.0E6 * mm / s**3, 5.0E8 * mm / s**4, 3.0E11 * mm / s**5);
      Short   : constant Feedrate_Profile_Times :=
        Optimal_Profile_For_Delta_V
          (0.02 * mm / s, 2.0E4 * mm / s**2, 2.0E6 * mm / s**3, 5.0E8 * mm / s**4, 3.0E11 * mm / s**5);
   begin
      T.Register;

      Check_Both ("Typical ramp", Typical, 3.0E11 * mm / s**5);
      Check_Both ("Short ramp", Short, 3.0E11 * mm / s**5);
      Check_Both ("Every phase", [1.0E-3 * s, 2.0E-3 * s, 5.0E-3 * s, 1.0E-2 * s], 1.0E9 * mm / s**5);
      Check_Both ("Crackle only", [1.0E-3 * s, 0.0 * s, 0.0 * s, 0.0 * s], 1.0E9 * mm / s**5);
      Check_Both ("No snap phase", [2.0E-4 * s, 0.0 * s, 3.0E-3 * s, 7.0E-2 * s], 1.0E10 * mm / s**5);
      Check_Both ("No time", [others => 0.0 * s], 1.0E9 * mm / s**5);

      --  A first phase far shorter than the spacing of the times around it. The closed form from which a later
      --  stage starts then lies below the end of the stage before it, by rounding.
      Check_Both
        ("Stage below the time spacing",
         [3.0784685220292232E-15 * s, 3.0181441583048523 * s, 0.0 * s, 7.6360268771757524E+02 * s],
         2.3124836011992973E+10 * mm / s**5);
      Check_Both
        ("Stage below the time spacing, shorter",
         [2.6443312065444899E-16 * s, 7.0908082192697564E-01 * s, 0.0 * s, 0.0 * s],
         3.9508230754068771E+10 * mm / s**5);
      Check_Ramp
        ("Long deceleration",
         [1.4628193371879255E-13 * s, 2.3846047049232819 * s, 0.0 * s, 8.1876974977224410E+04 * s],
         -2.8661547523909659E+09 * mm / s**5,
         1.9552094257722112E+02 * mm / s);

      Check_Just_Below_Rest ("Typical ramp to just below rest", Typical, 3.0E11 * mm / s**5);
      Check_Just_Below_Rest ("Short ramp to just below rest", Short, 3.0E11 * mm / s**5);
      Check_Just_Past_Rest ("Typical ramp to just past rest", Typical, 3.0E11 * mm / s**5);
      Check_Just_Past_Rest ("Short ramp to just past rest", Short, 3.0E11 * mm / s**5);

      declare
         --  A ramp which really turns back, by less than 2**-40 of its starting speed: it sheds exactly 8 mm/s, so
         --  its final speed, -2**-38 mm/s, and the distance of the exact ramp, 32 - 2**-35 mm, are machine numbers.
         --  It is still evaluated as ending at rest, which covers its final speed times its 8 s too much.
         Times     : constant Feedrate_Profile_Times := [1.0 * s, 0.0 * s, 0.0 * s, 0.0 * s];
         Cm        : constant Crackle := -1.0 * mm / s**5;
         Start_Vel : constant Velocity := (8.0 - 2.0**(-38)) * mm / s;
         Name      : constant String := "Ramp which turns back within the rest tolerance";
      begin
         T.Assert
           (Fast_Velocity_At_Max_Time (Times, Cm, Start_Vel) = -2.0**(-38) * mm / s,
            Name & ": the final speed is not -2**-38 mm/s");
         T.Assert
           (Start_Vel * Total_Time (Times) - Distance_At_Time (Times, Total_Time (Times), -Cm, 0.0 * mm / s)
            = (32.0 - 2.0**(-35)) * mm,
            Name & ": the forward evaluation is not the distance of the exact ramp");
         T.Assert
           (Distance_At_Time (Times, Total_Time (Times), Cm, Start_Vel) = 32.0 * mm,
            Name & ": the ramp is not evaluated as ending at rest");
      end;
      Check_Turns_Back ("Typical ramp which turns back", Typical, 3.0E11 * mm / s**5);
      Check_Turns_Back
        ("Ramp of every phase which turns back", [1.0E-3 * s, 2.0E-3 * s, 5.0E-3 * s, 1.0E-2 * s], 1.0E9 * mm / s**5);

      Check_Profile
        ("Profile between speeds", (Accel => Typical, Coast => 0.25 * s, Decel => Typical), 3.0E11 * mm / s**5,
         2.0 * mm / s);
      Check_Profile
        ("Profile between rests", (Accel => Typical, Coast => 0.25 * s, Decel => Typical), 3.0E11 * mm / s**5,
         0.0 * mm / s);
      Check_Profile
        ("Profile with no coast", (Accel => Typical, Coast => 0.0 * s, Decel => Short), 3.0E11 * mm / s**5,
         0.0 * mm / s);
      Check_Profile
        ("Profile with no acceleration",
         (Accel => [others => 0.0 * s], Coast => 0.0 * s, Decel => Typical),
         3.0E11 * mm / s**5,
         Fast_Velocity_At_Max_Time (Typical, 3.0E11 * mm / s**5, 0.0 * mm / s));
   end Test_Distance_At_Time_Is_Monotone;

   procedure Test_Mixed_Derivative_Straight_Line (T : in out Trendy_Test.Operation'Class) is
      Params : Kinematic_Parameters;
      Bounds : Unit_Speed_Axial_Derivative_Bounds;
      Result : Mixed_Derivative_Limit_Result;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E9 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E9 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E9 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E9 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E9 * mm / s**5];
      Params.Axial_Velocity_Maxes (X_Axis) := 100.0 * mm / s;
      Params.Axial_Acceleration_Maxes (X_Axis) := 200.0 * mm / s**2;
      Params.Axial_Jerk_Maxes (X_Axis) := 300.0 * mm / s**3;
      Params.Axial_Snap_Maxes (X_Axis) := 400.0 * mm / s**4;
      Params.Axial_Crackle_Maxes (X_Axis) := 500.0 * mm / s**5;
      Bounds.Velocity (X_Axis) := 1.0;

      Result := Mixed_Derivative_Limits (Params, Bounds, 1.0E6 * mm / s);

      T.Assert (Result.Valid, "Straight-line mixed derivative result should be valid");
      T.Assert (abs (Result.Max_Vel - 99.9 * mm / s) <= 1.0E-9 * mm / s, "Straight-line velocity limit");
      T.Assert
        (abs (Result.Limits.Acceleration_Max - 199.8 * mm / s**2) <= 1.0E-9 * mm / s**2,
         "Straight-line acceleration limit");
      T.Assert (abs (Result.Limits.Jerk_Max - 299.7 * mm / s**3) <= 1.0E-9 * mm / s**3, "Straight-line jerk limit");
      T.Assert (abs (Result.Limits.Snap_Max - 399.6 * mm / s**4) <= 1.0E-9 * mm / s**4, "Straight-line snap limit");
      T.Assert
        (abs (Result.Limits.Crackle_Max - 499.5 * mm / s**5) <= 1.0E-9 * mm / s**5, "Straight-line crackle limit");
   end Test_Mixed_Derivative_Straight_Line;

   procedure Test_Constant_Speed_Axial_Ceiling (T : in out Trendy_Test.Operation'Class) is
      Params   : Kinematic_Parameters;
      Bounds   : Unit_Speed_Axial_Derivative_Bounds;
      Ceiling  : Velocity;
      Expected : Velocity;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E9 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E9 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E9 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E9 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E9 * mm / s**5];
      Params.Axial_Velocity_Maxes (X_Axis) := 120.0 * mm / s;
      Params.Axial_Acceleration_Maxes (X_Axis) := 800.0 * mm / s**2;
      Params.Axial_Jerk_Maxes (X_Axis) := 6_000.0 * mm / s**3;
      Params.Axial_Snap_Maxes (X_Axis) := 80_000.0 * mm / s**4;
      Params.Axial_Crackle_Maxes (X_Axis) := 2_000_000.0 * mm / s**5;
      Bounds.Velocity (X_Axis) := 0.5;
      Bounds.Acceleration (X_Axis) := 0.25 / mm;
      Bounds.Jerk (X_Axis) := 0.05 / mm**2;
      Bounds.Snap (X_Axis) := 0.01 / mm**3;
      Bounds.Crackle (X_Axis) := 0.002 / mm**4;

      Expected :=
        Velocity'Min
          (0.999 * Params.Axial_Velocity_Maxes (X_Axis) / Bounds.Velocity (X_Axis),
           Velocity'Min
             (0.999 * (Params.Axial_Acceleration_Maxes (X_Axis) / Bounds.Acceleration (X_Axis))**0.5,
              Velocity'Min
                (0.999 * (Params.Axial_Jerk_Maxes (X_Axis) / Bounds.Jerk (X_Axis))**(1.0 / 3.0),
                 Velocity'Min
                   (0.999 * (Params.Axial_Snap_Maxes (X_Axis) / Bounds.Snap (X_Axis))**(1.0 / 4.0),
                    0.999 * (Params.Axial_Crackle_Maxes (X_Axis) / Bounds.Crackle (X_Axis))**(1.0 / 5.0)))));

      Ceiling := Constant_Speed_Axial_Ceiling (Params, Bounds, 1.0E6 * mm / s);

      T.Assert
        (abs (Ceiling - Expected) <= 1.0E-9 * Expected,
         "Constant-speed ceiling should be the minimum v^n derivative limit");
   end Test_Constant_Speed_Axial_Ceiling;

   procedure Test_Constant_Speed_Axial_Ceiling_Extreme_Ratios (T : in out Trendy_Test.Operation'Class) is
      Params   : Kinematic_Parameters;
      Bounds   : Unit_Speed_Axial_Derivative_Bounds;
      Ceiling  : Velocity;
      Expected : Velocity;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E100 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E100 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E100 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E100 * mm / s**5];

      Bounds.Crackle (X_Axis) := 1.0E-300 / mm**4;
      Expected := 0.999E80 * mm / s;
      Ceiling := Constant_Speed_Axial_Ceiling (Params, Bounds, 1.0E90 * mm / s);
      T.Assert
        (abs (Ceiling - Expected) <= 1.0E-12 * Expected,
         "Constant-speed ceiling should take the root without overflowing the ratio");

      Bounds := (others => <>);
      Params.Axial_Crackle_Maxes (X_Axis) := 1.0E-300 * mm / s**5;
      Bounds.Crackle (X_Axis) := 1.0E100 / mm**4;
      Expected := 0.999E-80 * mm / s;
      Ceiling := Constant_Speed_Axial_Ceiling (Params, Bounds, 1.0 * mm / s);
      T.Assert
        (abs (Ceiling - Expected) <= 1.0E-12 * Expected,
         "Constant-speed ceiling should take the root without underflowing the ratio");
      Bounds := (others => <>);
      Bounds.Velocity (Z_Axis) := Dimensionless'Adjacent (0.0, 1.0);
      Ceiling := Constant_Speed_Axial_Ceiling (Params, Bounds, 100.0 * mm / s);
      T.Assert (Ceiling = 100.0 * mm / s, "A subnormal zero-axis bound cannot overflow the speed ceiling");
      T.Assert
        (Nth_Root_Ratio (100.0, Bounds.Velocity (Z_Axis), 1) = Dimensionless'Last,
         "An unrepresentable ratio saturates at the largest finite result");
      T.Assert
        (Nth_Root_Ratio (Dimensionless'Last, 1.0, 1) = Dimensionless'Last,
         "The largest finite result remains representable at the exponent boundary");
      T.Assert
        (Nth_Root_Ratio (Dimensionless'Last, 0.5, 1) = Dimensionless'Last,
         "A result beyond the exponent boundary saturates without an exception");
      T.Assert
        (Nth_Root_Ratio (Bounds.Velocity (Z_Axis), 1.0, 1) = Bounds.Velocity (Z_Axis),
         "The smallest subnormal result is preserved");
      T.Assert
        (Nth_Root_Ratio (Bounds.Velocity (Z_Axis), 4.0, 1) = 0.0,
         "An unrepresentably small result underflows to zero without an exception");

      for Degree in 1 .. 5 loop
         for Sign in -1 .. 1 loop
            if Sign /= 0 then
               declare
                  Numerator   : constant Dimensionless := Dimensionless'Scaling (1.0, Sign * 900);
                  Denominator : constant Dimensionless := Dimensionless'Scaling (1.0, -Sign * 900);
                  Root        : constant Dimensionless := Nth_Root_Ratio (Numerator, Denominator, Degree);
                  Expected    : constant Dimensionless :=
                    (if Degree = 1
                     then (if Sign > 0 then Dimensionless'Last else 0.0)
                     else Dimensionless'Scaling (1.0, Sign * (1800 / Degree)));
               begin
                  T.Assert
                    (abs (Root - Expected) <= 1.0E-12 * Expected,
                     "All derivative orders handle ratios outside the floating-point range without exceptions");
               end;
            end if;
         end loop;
      end loop;
   end Test_Constant_Speed_Axial_Ceiling_Extreme_Ratios;

   procedure Test_Linear_Ratio_Normalization (T : in out Trendy_Test.Operation'Class) is
      type Exponents is array (Positive range <>) of Integer;
      Edges : constant Exponents := [-129, -128, -127, -1, 0, 1, 127, 128, 129];
   begin
      T.Register;
      for N of Edges loop
         for D of Edges loop
            for I in 0 .. 31 loop
               declare
                  Numerator   : constant Dimensionless := Dimensionless'Scaling (0.5 + Dimensionless (I) / 64.0, N);
                  Denominator : constant Dimensionless :=
                    Dimensionless'Scaling (0.5 + Dimensionless (31 - I) / 64.0, D);
                  Expected    : constant Dimensionless :=
                    Dimensionless'Scaling
                      (Dimensionless'Fraction (Numerator) / Dimensionless'Fraction (Denominator),
                       Dimensionless'Exponent (Numerator) - Dimensionless'Exponent (Denominator));
               begin
                  T.Assert
                    (Nth_Root_Ratio (Numerator, Denominator, 1) = Expected,
                     "Direct and exponent-normalized linear ratios agree exactly at fast-path boundaries");
               end;
            end loop;
         end loop;
      end loop;
   end Test_Linear_Ratio_Normalization;

   procedure Test_Product_Ratio_Extreme_Factors (T : in out Trendy_Test.Operation'Class) is
      type Exponents is array (Positive range <>) of Integer;
      Edges    : constant Exponents := [-700, -501, -500, -128, 0, 128, 500, 501, 700];
      Smallest : constant Dimensionless := Dimensionless'Adjacent (0.0, 1.0);
      Largest  : constant Dimensionless := Dimensionless'Last;
      Ratio    : Dimensionless;
   begin
      T.Register;

      --  A motor delta limit of the smallest subnormal, less the 0.999 safety factor, over a 32-unit-per-mm projection
      --  and a 1 ms interpolation interval allows 0.999 / 0.032 mm/s. Both 0.999 * Smallest and 0.001 * 32 * Smallest
      --  round away from their exact values, the latter to zero.
      Ratio := Product_Ratio (0.999, Smallest, 0.001, 32.0 * Smallest);
      T.Assert
        (abs (Ratio - 31.218_75) <= 1.0E-12 * 31.218_75,
         "A denominator product that would underflow should not remove a finite ceiling");

      T.Assert (Product_Ratio (Smallest, 1.0, Smallest, 1.0) = 1.0, "Equal subnormal factors cancel exactly");
      T.Assert (Product_Ratio (Largest, Largest, Largest, Largest) = 1.0, "Equal overflowing products cancel exactly");
      T.Assert (Product_Ratio (Largest, 2.0, 1.0, 1.0) = Largest, "An overflowing ratio saturates");
      T.Assert (Product_Ratio (Largest, Largest, Smallest, Smallest) = Largest, "An extreme ratio saturates");
      T.Assert (Product_Ratio (Smallest, Smallest, 1.0, 1.0) = 0.0, "An underflowing ratio becomes zero");
      T.Assert (Product_Ratio (Smallest, Smallest, Largest, Largest) = 0.0, "An extreme ratio becomes zero");
      T.Assert (Product_Ratio (0.0, 1.0, 0.0, 1.0) = 0.0, "A zero numerator factor gives zero");
      T.Assert (Product_Ratio (1.0, -1.0, 1.0, 1.0) = 0.0, "A negative numerator factor gives zero");
      T.Assert (Product_Ratio (1.0, 1.0, 1.0, 0.0) = Largest, "A zero denominator factor saturates");

      for E_Numerator of Edges loop
         for E_Denominator of Edges loop
            for I in 0 .. 15 loop
               declare
                  Numerator_Left    : constant Dimensionless :=
                    Dimensionless'Scaling (0.5 + Dimensionless (I) / 32.0, E_Numerator);
                  Numerator_Right   : constant Dimensionless :=
                    Dimensionless'Scaling (0.5 + Dimensionless (15 - I) / 37.0, 1 - E_Numerator);
                  Denominator_Left  : constant Dimensionless :=
                    Dimensionless'Scaling (0.5 + Dimensionless (I) / 41.0, E_Denominator);
                  Denominator_Right : constant Dimensionless :=
                    Dimensionless'Scaling (0.5 + Dimensionless (I) / 43.0, -E_Denominator);
               begin
                  T.Assert
                    (Product_Ratio (Numerator_Left, Numerator_Right, Denominator_Left, Denominator_Right)
                     = Nth_Root_Ratio (Numerator_Left * Numerator_Right, Denominator_Left * Denominator_Right, 1),
                     "Factors with normal products give exactly the quotient of their products");
               end;
            end loop;
         end loop;
      end loop;
   end Test_Product_Ratio_Extreme_Factors;

   procedure Test_Mixed_Derivative_Does_Not_Floor_Residual (T : in out Trendy_Test.Operation'Class) is
      Params   : Kinematic_Parameters;
      Bounds   : Unit_Speed_Axial_Derivative_Bounds;
      Result   : Mixed_Derivative_Limit_Result;
      Expected : constant Acceleration := 1.997_001E-9 * mm / s**2;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E100 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E100 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E100 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E100 * mm / s**5];
      Params.Axial_Acceleration_Maxes (X_Axis) := 1.0E-6 * mm / s**2;
      Bounds.Velocity (X_Axis) := 1.0;
      Bounds.Acceleration (X_Axis) := 1.0 / mm;

      Result := Mixed_Derivative_Limits (Params, Bounds, 1.0 * mm / s);

      T.Assert (Result.Valid, "Small residual derivative budget should remain valid");
      T.Assert
        (abs (Result.Limits.Acceleration_Max - Expected) <= 1.0E-9 * Expected,
         "Small residual acceleration budget must not be rounded up to a fixed floor");
      T.Assert
        (Bounds.Acceleration (X_Axis) * Result.Max_Vel**2 + Bounds.Velocity (X_Axis) * Result.Limits.Acceleration_Max
         <= Params.Axial_Acceleration_Maxes (X_Axis),
         "Returned acceleration limit must fit the axial acceleration budget");
   end Test_Mixed_Derivative_Does_Not_Floor_Residual;

   procedure Test_Mixed_Derivative_Stable_Snap_Quadratic (T : in out Trendy_Test.Operation'Class) is
      Params : Kinematic_Parameters;
      Bounds : Unit_Speed_Axial_Derivative_Bounds;
      Result : Mixed_Derivative_Limit_Result;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E100 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E100 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E100 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E100 * mm / s**5];
      Params.Axial_Acceleration_Maxes (X_Axis) := 1.0E12 * mm / s**2;
      Params.Axial_Jerk_Maxes (X_Axis) := 1.0E4 * mm / s**3;
      Params.Axial_Snap_Maxes (X_Axis) := 1.0 * mm / s**4;
      Bounds.Velocity (X_Axis) := 1.0;
      Bounds.Acceleration (X_Axis) := (1.0 / 3.0E24) / mm;
      Bounds.Jerk (X_Axis) := (5_000.0 / 3.0) / mm**2;

      Result := Mixed_Derivative_Limits (Params, Bounds, 1.0 * mm / s);

      T.Assert (Result.Valid, "Cancellation-stressed snap quadratic should remain valid");
      T.Assert
        (Result.Limits.Acceleration_Max > 9.98E-5 * mm / s**2
         and then Result.Limits.Acceleration_Max < 1.0E-4 * mm / s**2,
         "Snap quadratic should retain the positive root near 1e-16");
   end Test_Mixed_Derivative_Stable_Snap_Quadratic;

   procedure Test_Mixed_Derivative_Stable_Crackle_Quadratic (T : in out Trendy_Test.Operation'Class) is
      Params : Kinematic_Parameters;
      Bounds : Unit_Speed_Axial_Derivative_Bounds;
      Result : Mixed_Derivative_Limit_Result;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E100 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E100 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E100 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E100 * mm / s**5];
      Params.Axial_Acceleration_Maxes (X_Axis) := 1.0E12 * mm / s**2;
      Params.Axial_Jerk_Maxes (X_Axis) := 1.0E4 * mm / s**3;
      Params.Axial_Snap_Maxes (X_Axis) := 1.0E4 * mm / s**4;
      Params.Axial_Crackle_Maxes (X_Axis) := 1.0 * mm / s**5;
      Bounds.Velocity (X_Axis) := 1.0;
      Bounds.Jerk (X_Axis) := (1.0 / 15.0E24) / mm**2;
      Bounds.Snap (X_Axis) := 1_000.0 / mm**3;

      Result := Mixed_Derivative_Limits (Params, Bounds, 1.0 * mm / s);

      T.Assert (Result.Valid, "Cancellation-stressed crackle quadratic should remain valid");
      T.Assert
        (Result.Limits.Acceleration_Max > 9.98E-5 * mm / s**2
         and then Result.Limits.Acceleration_Max < 1.0E-4 * mm / s**2,
         "Crackle quadratic should retain the positive root near 1e-16");
   end Test_Mixed_Derivative_Stable_Crackle_Quadratic;

   procedure Test_Mixed_Derivative_Quadratic_Exponent_Range (T : in out Trendy_Test.Operation'Class) is
      Params   : Kinematic_Parameters;
      Bounds   : Unit_Speed_Axial_Derivative_Bounds;
      Result   : Mixed_Derivative_Limit_Result;
      Expected : constant Acceleration := 0.999 * Dimensionless_Math.Sqrt (1.0E100 / (15.0E14 + 10.0E10)) * mm / s**2;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E100 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E100 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E100 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E100 * mm / s**5];
      --  Conservative component bounds for a circle of radius 1e-10 mm. Both the speed and configured
      --  derivative limits are within the user configuration ranges. The unscaled acceleration is 1e100,
      --  so the snap quadratic has Q = 3e210 and R approximately 1e100: 4QR overflows Dimensionless.
      Bounds :=
        (Velocity     => [X_Axis | Y_Axis => 1.0, others => 0.0],
         Acceleration => [X_Axis | Y_Axis => 1.0E10 / mm, others => 0.0 / mm],
         Jerk         => [X_Axis | Y_Axis => 1.0E20 / mm**2, others => 0.0 / mm**2],
         Snap         => [X_Axis | Y_Axis => 1.0E30 / mm**3, others => 0.0 / mm**3],
         Crackle      => [X_Axis | Y_Axis => 1.0E40 / mm**4, others => 0.0 / mm**4]);

      Result := Mixed_Derivative_Limits (Params, Bounds, 1.0E-6 * mm / s);

      T.Assert (Result.Valid, "An unrepresentable quadratic discriminant must retain its finite positive root");
      --  Crackle is the tightest budget. Its quadratic part is (15e14 + 10e10) times the squared returned
      --  acceleration; at the root, its fixed and linear parts are negligible at Dimensionless precision.
      T.Assert
        (abs (Result.Limits.Acceleration_Max - Expected) <= 1.0E-12 * Expected,
         "The finite acceleration limit must survive discriminants beyond Dimensionless'Last");
   end Test_Mixed_Derivative_Quadratic_Exponent_Range;

   procedure Test_Mixed_Derivative_Scaled_Powers (T : in out Trendy_Test.Operation'Class) is
      Params : Kinematic_Parameters;
      Bounds : Unit_Speed_Axial_Derivative_Bounds;
      Result : Mixed_Derivative_Limit_Result;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E100 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E100 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E100 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E100 * mm / s**5];

      Result := Mixed_Derivative_Limits (Params, Bounds, 1.0E80 * mm / s);
      T.Assert (Result.Valid, "Zero derivative coefficients must suppress otherwise overflowing velocity powers");
      T.Assert (Result.Max_Vel = 1.0E80 * mm / s, "Zero derivative bounds should not reduce velocity");

      Bounds.Crackle (X_Axis) := 1.0E-300 / mm**4;
      Result := Mixed_Derivative_Limits (Params, Bounds, 1.0E90 * mm / s);
      T.Assert (Result.Valid, "A finite coefficient times an unrepresentable raw velocity power should remain valid");
      T.Assert
        (abs (Result.Max_Vel - 0.999E80 * mm / s) <= 1.0E-12 * Result.Max_Vel,
         "Scaled fifth-power constraint should preserve its finite result");
   end Test_Mixed_Derivative_Scaled_Powers;

   procedure Test_Mixed_Derivative_Curved_Window_Reduces_Limits (T : in out Trendy_Test.Operation'Class) is
      Params          : Kinematic_Parameters;
      Straight_Bounds : Unit_Speed_Axial_Derivative_Bounds;
      Curved_Bounds   : Unit_Speed_Axial_Derivative_Bounds;
      Straight_Result : Mixed_Derivative_Limit_Result;
      Curved_Result   : Mixed_Derivative_Limit_Result;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E9 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E9 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E6 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E12 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E18 * mm / s**5];
      Params.Axial_Acceleration_Maxes (X_Axis) := 200.0 * mm / s**2;
      Straight_Bounds.Velocity (X_Axis) := 1.0;
      Curved_Bounds := Straight_Bounds;
      Curved_Bounds.Acceleration (X_Axis) := 0.5 / mm;

      Straight_Result := Mixed_Derivative_Limits (Params, Straight_Bounds, 10.0 * mm / s);
      Curved_Result := Mixed_Derivative_Limits (Params, Curved_Bounds, 10.0 * mm / s);

      T.Assert (Straight_Result.Valid, "Straight mixed derivative result should be valid");
      T.Assert (Curved_Result.Valid, "Curved mixed derivative result should be valid");
      T.Assert
        (Curved_Result.Limits.Acceleration_Max < Straight_Result.Limits.Acceleration_Max,
         "Curved window should reserve axial acceleration budget");
      T.Assert
        (abs (Curved_Result.Limits.Acceleration_Max - 149.85 * mm / s**2) <= 1.0E-6 * mm / s**2,
         "Curved acceleration limit should account for x2*v^2");
   end Test_Mixed_Derivative_Curved_Window_Reduces_Limits;

   procedure Test_Fast_Vs_Slow (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm        : constant Crackle := 1000.0 * mm / s**5;
      Sm        : constant Snap := 10.0 * mm / s**4;
      Jm        : constant Jerk := 1.0 * mm / s**3;
      Am        : constant Acceleration := 10.0 * mm / s**2;
      Start_Vel : constant Velocity := 10.0 * mm / s;
      Dist      : constant Length := 100.0 * mm;
      Profile   : constant Feedrate_Profile_Times := Optimal_Profile_For_Distance (Start_Vel, Dist, Am, Jm, Sm, Cm);

      Total_T : constant Time := Total_Time (Profile);

      Fast_Dist : constant Length := Fast_Distance_At_Max_Time (Profile, Cm, Start_Vel);
      Slow_Dist : constant Length := Distance_At_Time (Profile, Total_T, Cm, Start_Vel);

      Fast_Vel : constant Velocity := Fast_Velocity_At_Max_Time (Profile, Cm, Start_Vel);
      Slow_Vel : constant Velocity := Velocity_At_Time (Profile, Total_T, Cm, Start_Vel);

      T.Assert
        (abs (Fast_Dist - Slow_Dist) < 0.001 * mm,
         "Fast vs Slow Distance Mismatch: " & Fast_Dist'Image & " vs " & Slow_Dist'Image);
      T.Assert
        (abs (Fast_Vel - Slow_Vel) < 0.001 * mm / s,
         "Fast vs Slow Velocity Mismatch: " & Fast_Vel'Image & " vs " & Slow_Vel'Image);
   end Test_Fast_Vs_Slow;

   procedure Test_Integration_Acceleration_To_Velocity (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm           : constant Crackle := 1000.0 * mm / s**5;
      Profile      : constant Feedrate_Profile_Times := [4.0 * s, 5.0 * s, 6.0 * s, 7.0 * s];
      Start_Vel    : constant Velocity := 0.0 * mm / s;
      Dt           : constant Time := 0.00001 * s;
      Num_Steps    : constant Integer := Integer (Float (Total_Time (Profile) / Dt));
      Current_Vel  : Velocity := Velocity_At_Time (Profile, 0.0 * s, Cm, Start_Vel);
      Step_Time    : Time;
      Step_Accel   : Acceleration;
      Expected_Vel : Velocity;

      for I in 1 .. Num_Steps loop
         Step_Time := Dimensionless (I) * Dt;

         Step_Accel := Acceleration_At_Time (Profile, Step_Time, Cm);
         Expected_Vel := Velocity_At_Time (Profile, Step_Time, Cm, Start_Vel);
         Current_Vel := Current_Vel + Step_Accel * Dt;

         T.Assert
           (abs (Current_Vel - Expected_Vel) <= 1.0E-4 * abs Expected_Vel + 1.0E-5 * mm / s,
            "Velocity integration failed at "
            & Step_Time'Image
            & ": "
            & Current_Vel'Image
            & " vs "
            & Expected_Vel'Image);
      end loop;
   end Test_Integration_Acceleration_To_Velocity;

   procedure Test_Integration_Crackle_To_Snap (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm            : constant Crackle := 1000.0 * mm / s**5;
      Profile       : constant Feedrate_Profile_Times := [4.0 * s, 5.0 * s, 6.0 * s, 7.0 * s];
      Dt            : constant Time := 0.00001 * s;
      Num_Steps     : constant Integer := Integer (Float (Total_Time (Profile) / Dt));
      Current_Snap  : Snap := Snap_At_Time (Profile, 0.0 * s, Cm);
      Step_Time     : Time;
      Step_Crackle  : Crackle;
      Expected_Snap : Snap;

      for I in 1 .. Num_Steps loop
         Step_Time := Dimensionless (I) * Dt;

         Step_Crackle := Crackle_At_Time (Profile, Step_Time, Cm);
         Expected_Snap := Snap_At_Time (Profile, Step_Time, Cm);
         Current_Snap := Current_Snap + Step_Crackle * Dt;

         T.Assert
           (abs (Current_Snap - Expected_Snap) <= Snap'Max (1.0E-7 * abs Expected_Snap, 1.0 * mm / s**4),
            "Snap integration failed at "
            & Step_Time'Image
            & ": "
            & Current_Snap'Image
            & " vs "
            & Expected_Snap'Image);
      end loop;
   end Test_Integration_Crackle_To_Snap;

   procedure Test_Integration_Jerk_To_Acceleration (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm             : constant Crackle := 1000.0 * mm / s**5;
      Profile        : constant Feedrate_Profile_Times := [4.0 * s, 5.0 * s, 6.0 * s, 7.0 * s];
      Dt             : constant Time := 0.00001 * s;
      Total_T        : constant Time := Total_Time (Profile);
      Num_Steps      : constant Integer := Integer (Float (Total_T / Dt));
      Current_Accel  : Acceleration := Acceleration_At_Time (Profile, 0.0 * s, Cm);
      Time_T         : Time;
      Step_Jerk      : Jerk;
      Expected_Accel : Acceleration;

      for I in 1 .. Num_Steps loop
         Time_T := Dimensionless (I) * Dt;

         Step_Jerk := Jerk_At_Time (Profile, Time_T, Cm);
         Expected_Accel := Acceleration_At_Time (Profile, Time_T, Cm);
         Current_Accel := Current_Accel + Step_Jerk * Dt;

         T.Assert
           (abs (Current_Accel - Expected_Accel) <= 1.0E-5 * abs Expected_Accel + 1.0E-2 * mm / s**2,
            "Acceleration integration failed at "
            & Time_T'Image
            & ": "
            & Current_Accel'Image
            & " vs "
            & Expected_Accel'Image);
      end loop;
   end Test_Integration_Jerk_To_Acceleration;

   procedure Test_Integration_Snap_To_Jerk (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm            : constant Crackle := 1000.0 * mm / s**5;
      Profile       : constant Feedrate_Profile_Times := [4.0 * s, 5.0 * s, 6.0 * s, 7.0 * s];
      Dt            : constant Time := 0.00001 * s;
      Num_Steps     : constant Integer := Integer (Float (Total_Time (Profile) / Dt)) - 1;
      Current_Jerk  : Jerk := Jerk_At_Time (Profile, 0.0 * s, Cm);
      Step_Time     : Time;
      Step_Snap     : Snap;
      Expected_Jerk : Jerk;

      for I in 1 .. Num_Steps loop
         Step_Time := Dimensionless (I) * Dt;

         Step_Snap := Snap_At_Time (Profile, Step_Time, Cm);
         Expected_Jerk := Jerk_At_Time (Profile, Step_Time, Cm);
         Current_Jerk := Current_Jerk + Step_Snap * Dt;

         T.Assert
           (abs (Current_Jerk - Expected_Jerk) <= Jerk'Max (1.0E-10 * abs Expected_Jerk, 1.0 * mm / s**3),
            "Jerk integration failed at "
            & Step_Time'Image
            & ": "
            & Current_Jerk'Image
            & " vs "
            & Expected_Jerk'Image);
      end loop;
   end Test_Integration_Snap_To_Jerk;

   procedure Test_Integration_Velocity_To_Distance (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm            : constant Crackle := 1000.0 * mm / s**5;
      Profile       : constant Feedrate_Profile_Times := [4.0 * s, 5.0 * s, 6.0 * s, 7.0 * s];
      Start_Vel     : constant Velocity := 0.0 * mm / s;
      Dt            : constant Time := 0.00001 * s;
      Num_Steps     : constant Integer := Integer (Float (Total_Time (Profile) / Dt));
      Current_Dist  : Length := Distance_At_Time (Profile, 0.0 * s, Cm, Start_Vel);
      Step_Time     : Time;
      Step_Vel      : Velocity;
      Expected_Dist : Length;

      for I in 1 .. Num_Steps loop
         Step_Time := Dimensionless (I) * Dt;

         Step_Vel := Velocity_At_Time (Profile, Step_Time, Cm, Start_Vel);
         Expected_Dist := Distance_At_Time (Profile, Step_Time, Cm, Start_Vel);
         Current_Dist := Current_Dist + Step_Vel * Dt;

         T.Assert
           (abs (Current_Dist - Expected_Dist) <= 1.0E-3 * abs Expected_Dist + 1.0E-5 * mm,
            "Distance integration failed at "
            & Step_Time'Image
            & ": "
            & Current_Dist'Image
            & " vs "
            & Expected_Dist'Image);
      end loop;
   end Test_Integration_Velocity_To_Distance;

   procedure Test_Optimal_Full_Profile_Constraint_Errors (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm   : constant Crackle := 1000.0 * mm / s**5;
      Sm   : constant Snap := 10.0 * mm / s**4;
      Jm   : constant Jerk := 1.0 * mm / s**3;
      Am   : constant Acceleration := 10.0 * mm / s**2;
      Vm   : constant Velocity := 100.0 * mm / s;
      Vs   : constant Velocity := 10.0 * mm / s;
      Ve   : constant Velocity := 20.0 * mm / s;
      Dist : constant Length := 0.001 * mm; --  Too short to decel

      Profile : constant Feedrate_Profile := Optimal_Full_Profile (Vs, Vm, Ve, Dist, Am, Jm, Sm, Cm)
      with Unreferenced;

      T.Fail ("Should have raised Constraint_Error for too short distance");
   exception
      when Constraint_Error =>
         null;
   end Test_Optimal_Full_Profile_Constraint_Errors;

   procedure Test_Optimal_Full_Profile_Errors (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      Profile : Feedrate_Profile;

      begin
         Profile := Optimal_Full_Profile (0.0 * mm / s, 10.0 * mm / s, 20.0 * mm / s, 100.0 * mm, Am, Jm, Sm, Cm);
         T.Fail ("Should have raised Constraint_Error (Max_Vel < End_Vel)");
      exception
         when Constraint_Error =>
            null;
      end;

      Profile := Optimal_Full_Profile (0.0 * mm / s, 10.0 * mm / s, 0.0 * mm / s, 0.0 * mm, Am, Jm, Sm, Cm);
      T.Assert (Total_Time (Profile) = 0.0 * s, "Zero distance should result in zero time profile");

      Profile := Optimal_Full_Profile (5.0 * mm / s, 10.0 * mm / s, 5.0 * mm / s, 0.0 * mm, Am, Jm, Sm, Cm);
      T.Assert (Total_Time (Profile) = 0.0 * s, "An empty profile can preserve a nonzero velocity");
      for Accelerating in Boolean loop
         begin
            Profile :=
              Optimal_Full_Profile
                ((if Accelerating then 0.0 else 5.0) * mm / s,
                 10.0 * mm / s,
                 (if Accelerating then 5.0 else 0.0) * mm / s,
                 0.0 * mm,
                 Am,
                 Jm,
                 Sm,
                 Cm);
            T.Fail ("A zero-distance velocity change must be rejected");
         exception
            when Constraint_Error =>
               null;
         end;
      end loop;
   end Test_Optimal_Full_Profile_Errors;

   procedure Test_Optimal_Full_Profile_Impossible (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm   : constant Crackle := 1000.0 * mm / s**5;
      Sm   : constant Snap := 10.0 * mm / s**4;
      Jm   : constant Jerk := 1.0 * mm / s**3;
      Am   : constant Acceleration := 10.0 * mm / s**2;
      Vm   : constant Velocity := 10.0 * mm / s;
      Vs   : constant Velocity := 100.0 * mm / s; --  > Vm
      Ve   : constant Velocity := 0.0 * mm / s;
      Dist : constant Length := 100.0 * mm;

      Profile : constant Feedrate_Profile := Optimal_Full_Profile (Vs, Vm, Ve, Dist, Am, Jm, Sm, Cm)
      with Unreferenced;

      T.Fail ("Should have raised Constraint_Error");
   exception
      when Constraint_Error =>
         null;
   end Test_Optimal_Full_Profile_Impossible;

   procedure Test_Try_Optimal_Full_Profile (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;
      Vm : constant Velocity := 100.0 * mm / s;
      Vs : constant Velocity := 10.0 * mm / s;
      Ve : constant Velocity := 20.0 * mm / s;

      Too_Short : constant Full_Profile_Result := Try_Optimal_Full_Profile (Vs, Vm, Ve, 0.001 * mm, Am, Jm, Sm, Cm);
      Feasible  : constant Full_Profile_Result := Try_Optimal_Full_Profile (Vs, Vm, Ve, 1000.0 * mm, Am, Jm, Sm, Cm);
      Empty     : constant Full_Profile_Result := Try_Optimal_Full_Profile (Vs, Vm, Vs, 0.0 * mm, Am, Jm, Sm, Cm);

      T.Assert (not Too_Short.Reachable, "A distance too short for the speed change must be reported, not raised");
      T.Assert (Total_Time (Too_Short.Profile) = 0.0 * s, "An unreachable result must hold an empty profile");
      T.Assert (Feasible.Reachable, "A long enough distance must be reachable");
      T.Assert
        (Feasible.Profile = Optimal_Full_Profile (Vs, Vm, Ve, 1000.0 * mm, Am, Jm, Sm, Cm),
         "A reachable result must hold the profile that Optimal_Full_Profile returns");
      T.Assert (Empty.Reachable, "A zero-distance profile that keeps its velocity is reachable");
      T.Assert (Total_Time (Empty.Profile) = 0.0 * s, "A zero-distance profile must be empty");

      begin
         declare
            Invalid : constant Full_Profile_Result :=
              Try_Optimal_Full_Profile (Vs, Vs, Ve, 1000.0 * mm, Am, Jm, Sm, Cm)
            with Unreferenced;
         begin
            T.Fail ("Errors other than an unreachable End_Vel must still raise Constraint_Error");
         end;
      exception
         when Constraint_Error =>
            null;
      end;
   end Test_Try_Optimal_Full_Profile;

   procedure Test_Full_Profile_Whose_Ramps_Fill_Distance (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      --  A distance which is the rounded sum of the distances of the two ramps to and from Max_Vel leaves nothing to
      --  coast. The real sum can be a little above the rounded one, and what is left of the distance after the two
      --  ramps are taken from it is then a few units in the last place below zero. That must give a profile
      --  without a coast, not a negative coast time which Profile_Is_Valid rejects.
      Am     : constant Acceleration := 2_000.0 * mm / s**2;
      Jm     : constant Jerk := 2.0E5 * mm / s**3;
      Sm     : constant Snap := 4.0E7 * mm / s**4;
      Cm     : constant Crackle := 1.0E10 * mm / s**5;
      Solver : constant Delta_V_Solver := Prepare_Delta_V (Am, Jm, Sm, Cm);

      Below_Zero : Natural := 0;
      --  How many of the requests leave less than nothing after the ramps.

      for I in 1 .. 200 loop
         for J in 0 .. 2 loop
            declare
               Vs             : constant Velocity := Dimensionless (J) * 7.3 * mm / s;
               Vm             : constant Velocity := (20.0 + Dimensionless (I) * 0.37) * mm / s;
               Ve             : constant Velocity := Dimensionless ((I * 7 + J) mod 13) * 1.1 * mm / s;
               Accel          : constant Feedrate_Profile_Times := Optimal_Profile_For_Delta_V (Solver, Vs - Vm);
               Decel          : constant Feedrate_Profile_Times :=
                 (if Vs = Ve then Accel else Optimal_Profile_For_Delta_V (Solver, Ve - Vm));
               Accel_Distance : constant Length := Fast_Distance_At_Max_Time (Accel, Cm, Vs);
               Decel_Distance : constant Length := Fast_Distance_At_Max_Time (Decel, -Cm, Vm);
               Dist           : constant Length := Accel_Distance + Decel_Distance;
               Result         : Full_Profile_Result;
            begin
               if Dist - Accel_Distance - Decel_Distance < 0.0 * mm then
                  Below_Zero := Below_Zero + 1;
               end if;
               Result := Try_Optimal_Full_Profile (Vs, Vm, Ve, Dist, Am, Jm, Sm, Cm);
               T.Assert (Result.Reachable, "A distance which the two ramps fill must be reachable");
               T.Assert
                 (Profile_Is_Valid (Result.Profile, Dist, Vs, Ve, Cm),
                  "A distance which the two ramps fill must give a valid profile");
               T.Assert (Result.Profile.Coast >= 0.0 * s, "A coast time must not be negative");
            exception
               when Constraint_Error =>
                  T.Fail
                    ("A distance which the two ramps fill must not raise: Vs =" & Vs'Image & ", Vm =" & Vm'Image
                     & ", Ve =" & Ve'Image);
            end;
         end loop;
      end loop;
      T.Assert (Below_Zero > 0, "Some request must leave less than nothing after its ramps, or this tests nothing");
   end Test_Full_Profile_Whose_Ramps_Fill_Distance;

   procedure Test_Regular_Full_Profile_Requests (T : in out Trendy_Test.Operation'Class) is
      --  A request is regular when each limit alone reaches its highest speed within 2**16 s and its distance takes
      --  at most 2**96 s at that speed. Try_Optimal_Full_Profile is proved to raise nothing for one, and to return a
      --  valid profile of short times unless the end speed cannot be reached. This runs it over limits which are
      --  many orders of magnitude apart, where the ramp which reaches every limit is astronomically long.
      type Exponent_List is array (1 .. 4) of Dimensionless;
      Exponents : constant Exponent_List := [-60.0, -10.0, 20.0, 70.0];

      Phase_Top : constant Time := 2.0**17 * s;
      Coast_Top : constant Time := 2.0**97 * s;

      Reached : Natural := 0;

      procedure Check
        (Vs, Vm, Ve : Velocity; Dist : Length; Am : Acceleration; Jm : Jerk; Sm : Snap; Cm : Crackle);
      --  Ask for a profile and check what is returned.

      procedure Check
        (Vs, Vm, Ve : Velocity; Dist : Length; Am : Acceleration; Jm : Jerk; Sm : Snap; Cm : Crackle)
      is
         Result : Full_Profile_Result;
      begin
         Result := Try_Optimal_Full_Profile (Vs, Vm, Ve, Dist, Am, Jm, Sm, Cm);
         if Result.Reachable then
            Reached := Reached + 1;
            T.Assert
              (Profile_Is_Valid (Result.Profile, Dist, Vs, Ve, Cm), "The profile of a regular request must be valid");
            T.Assert
              ((for all Phase of Result.Profile.Accel => Phase <= Phase_Top)
               and then (for all Phase of Result.Profile.Decel => Phase <= Phase_Top)
               and then Result.Profile.Coast <= Coast_Top,
               "The times of the profile of a regular request must be short");
         end if;
      exception
         when Constraint_Error =>
            T.Fail
              ("A regular request must not raise: Vs =" & Vs'Image & ", Vm =" & Vm'Image & ", Ve =" & Ve'Image
               & ", Dist =" & Dist'Image & ", Am =" & Am'Image & ", Jm =" & Jm'Image & ", Sm =" & Sm'Image
               & ", Cm =" & Cm'Image);
      end Check;
   begin
      T.Register;

      for A_Exponent of Exponents loop
         for J_Exponent of Exponents loop
            for S_Exponent of Exponents loop
               for C_Exponent of Exponents loop
                  declare
                     A_Max : constant Dimensionless := Dimensionless_Math."**" (2.0, A_Exponent);
                     J_Max : constant Dimensionless := Dimensionless_Math."**" (2.0, J_Exponent);
                     S_Max : constant Dimensionless := Dimensionless_Math."**" (2.0, S_Exponent);
                     C_Max : constant Dimensionless := Dimensionless_Math."**" (2.0, C_Exponent);
                     Top   : constant Dimensionless :=
                       0.999_999
                       * Dimensionless'Min
                           (Dimensionless'Min (A_Max * 2.0**16, J_Max * 2.0**32),
                            Dimensionless'Min (Dimensionless'Min (S_Max * 2.0**49, C_Max * 2.0**67), 2.0**80));
                     --  The highest speed which is regular for these limits.

                     Am : constant Acceleration := A_Max * mm / s**2;
                     Jm : constant Jerk := J_Max * mm / s**3;
                     Sm : constant Snap := S_Max * mm / s**4;
                     Cm : constant Crackle := C_Max * mm / s**5;
                  begin
                     for Slower in 0 .. 1 loop
                        declare
                           Peak     : constant Dimensionless := (if Slower = 0 then Top else Top * 2.0**(-30));
                           Farthest : constant Dimensionless :=
                             0.999_999 * Dimensionless'Min (2.0**80, Peak * 2.0**96);
                           Vm       : constant Velocity := Peak * mm / s;
                           Rest     : constant Velocity := 0.0 * mm / s;
                        begin
                           if Peak >= 2.0**(-80) then
                              for Shorter in 0 .. 2 loop
                                 declare
                                    Dist : constant Length :=
                                      Dimensionless'Max
                                        (2.0**(-80),
                                         Farthest * Dimensionless_Math."**" (2.0, -50.0 * Dimensionless (Shorter)))
                                      * mm;
                                 begin
                                    Check (Rest, Vm, Rest, Dist, Am, Jm, Sm, Cm);
                                    Check (Rest, Vm, Vm, Dist, Am, Jm, Sm, Cm);
                                    Check (Vm, Vm, Rest, Dist, Am, Jm, Sm, Cm);
                                    Check (Vm / 3.0, Vm, Vm / 5.0, Dist, Am, Jm, Sm, Cm);
                                    Check (Vm / 2.0, Vm, Vm / 2.0, Dist, Am, Jm, Sm, Cm);
                                    Check (Vm, Vm, Vm, Dist, Am, Jm, Sm, Cm);
                                 end;
                              end loop;
                           end if;
                        end;
                     end loop;
                  end;
               end loop;
            end loop;
         end loop;
      end loop;
      T.Assert (Reached > 1_000, "Most of these requests must be reachable, or this tests little");
   end Test_Regular_Full_Profile_Requests;

   procedure Check_Full_Profile
     (Start_Vel : Velocity;
      Max_Vel   : Velocity;
      End_Vel   : Velocity;
      Distance  : Length;
      Am        : Acceleration;
      Jm        : Jerk;
      Sm        : Snap;
      Cm        : Crackle;
      Name      : String;
      T         : in out Trendy_Test.Operation'Class)
   is
      Profile : constant Feedrate_Profile :=
        Optimal_Full_Profile (Start_Vel, Max_Vel, End_Vel, Distance, Am, Jm, Sm, Cm);

      Total_T : constant Time := Total_Time (Profile);
      Steps   : constant Integer := 2000;
      Dt      : constant Time := Total_T / Dimensionless (Steps);
      Time_T  : Time;
      Acc     : Acceleration;
      Jrk     : Jerk;
      Snp     : Snap;
      Crk     : Crackle;
      V       : Velocity;
      D       : Length;
      Epsilon : constant := 0.0001;
   begin
      for I in 0 .. Steps loop
         Time_T := Dimensionless (I) * Dt;
         if Time_T > Total_T then
            Time_T := Total_T;
         end if;

         Acc := Acceleration_At_Time (Profile, Time_T, Cm);
         Jrk := Jerk_At_Time (Profile, Time_T, Cm);
         Snp := Snap_At_Time (Profile, Time_T, Cm);
         Crk := Crackle_At_Time (Profile, Time_T, Cm);
         V := Velocity_At_Time (Profile, Time_T, Cm, Start_Vel);

         T.Assert
           (abs Acc <= Am + Am * Epsilon,
            Name & ": Max Acceleration exceeded at " & Time_T'Image & " (" & Acc'Image & ")");
         T.Assert
           (abs Jrk <= Jm + Jm * Epsilon, Name & ": Max Jerk exceeded at " & Time_T'Image & " (" & Jrk'Image & ")");
         T.Assert
           (abs Snp <= Sm + Sm * Epsilon, Name & ": Max Snap exceeded at " & Time_T'Image & " (" & Snp'Image & ")");
         T.Assert
           (abs Crk <= Cm + Cm * Epsilon, Name & ": Max Crackle exceeded at " & Time_T'Image & " (" & Crk'Image & ")");
         T.Assert
           (abs V <= Max_Vel + Max_Vel * Epsilon,
            Name & ": Max Velocity exceeded at " & Time_T'Image & " (" & V'Image & ")");
         T.Assert
           (V >= -1.0 * Epsilon * mm / s, Name & ": Negative Velocity at " & Time_T'Image & " (" & V'Image & ")");
      end loop;

      D := Distance_At_Time (Profile, Total_T, Cm, Start_Vel);
      T.Assert
        (abs (D - Distance) <= 1.0E-12 * Distance,
         Name & ": Incorrect end distance " & D'Image & " vs " & Distance'Image);
      declare
         Before_End      : constant Time := Time'Adjacent (Total_T, 0.0 * s);
         Before_Distance : constant Length := Distance_At_Time (Profile, Before_End, Cm, Start_Vel);
      begin
         T.Assert
           (abs (Before_Distance - Distance) <= 1.0E-12 * Distance + Max_Vel * (Total_T - Before_End),
            Name & ": Position must approach the endpoint without a jump");
      end;

      V := Velocity_At_Time (Profile, Total_T, Cm, Start_Vel);
      T.Assert
        (abs (V - End_Vel) <= 1.0E-12 * Max_Vel,
         Name & ": Incorrect end velocity " & V'Image & " vs " & End_Vel'Image);
   end Check_Full_Profile;

   procedure Test_Optimal_Full_Profile_Reach_Max_Vel (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm   : constant Crackle := 1000.0 * mm / s**5;
      Sm   : constant Snap := 10.0 * mm / s**4;
      Jm   : constant Jerk := 1.0 * mm / s**3;
      Am   : constant Acceleration := 10.0 * mm / s**2;
      Vm   : constant Velocity := 20.0 * mm / s;
      Vs   : constant Velocity := 0.0 * mm / s;
      Ve   : constant Velocity := 0.0 * mm / s;
      Dist : constant Length := 1000.0 * mm;

      Check_Full_Profile (Vs, Vm, Ve, Dist, Am, Jm, Sm, Cm, "Reach Max Vel", T);
   end Test_Optimal_Full_Profile_Reach_Max_Vel;

   procedure Test_Optimal_Full_Profile_Start_End_Constraints (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm   : constant Crackle := 1000.0 * mm / s**5;
      Sm   : constant Snap := 10.0 * mm / s**4;
      Jm   : constant Jerk := 1.0 * mm / s**3;
      Am   : constant Acceleration := 10.0 * mm / s**2;
      Vm   : constant Velocity := 50.0 * mm / s;
      Vs   : constant Velocity := 10.0 * mm / s;
      Ve   : constant Velocity := 20.0 * mm / s;
      Dist : constant Length := 500.0 * mm;

      Check_Full_Profile (Vs, Vm, Ve, Dist, Am, Jm, Sm, Cm, "Start/End Constraints", T);
   end Test_Optimal_Full_Profile_Start_End_Constraints;

   procedure Test_Optimal_Full_Profile_Triangle (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm   : constant Crackle := 1000.0 * mm / s**5;
      Sm   : constant Snap := 10.0 * mm / s**4;
      Jm   : constant Jerk := 1.0 * mm / s**3;
      Am   : constant Acceleration := 10.0 * mm / s**2;
      Vm   : constant Velocity := 1000.0 * mm / s; -- Unreachable
      Vs   : constant Velocity := 0.0 * mm / s;
      Ve   : constant Velocity := 0.0 * mm / s;
      Dist : constant Length := 10.0 * mm;

      Check_Full_Profile (Vs, Vm, Ve, Dist, Am, Jm, Sm, Cm, "Triangle", T);
   end Test_Optimal_Full_Profile_Triangle;

   procedure Test_Optimal_Full_Profile_Short_Triangle_Distance_Closure (T : in out Trendy_Test.Operation'Class) is
      procedure Check (Start_Vel : Velocity; Max_Vel : Velocity; End_Vel : Velocity; Distance : Length; Name : String);

      Am : constant Acceleration := 5_000.0 * mm / s**2;
      Jm : constant Jerk := 500_000.0 * mm / s**3;
      Sm : constant Snap := 500_000_000.0 * mm / s**4;
      Cm : constant Crackle := 500_000_000_000.0 * mm / s**5;

      procedure Check (Start_Vel : Velocity; Max_Vel : Velocity; End_Vel : Velocity; Distance : Length; Name : String)
      is
         Profile : constant Feedrate_Profile :=
           Optimal_Full_Profile (Start_Vel, Max_Vel, End_Vel, Distance, Am, Jm, Sm, Cm);
         Actual  : constant Length := Distance_At_Time (Profile, Total_Time (Profile), Cm, Start_Vel);
         Error   : constant Length := Actual - Distance;
      begin
         T.Assert (abs Error <= 1.0E-9 * mm, Name & ": distance closure error " & Error'Image);
      end Check;
   begin
      T.Register;

      Check (26.929_5 * mm / s, 250.0 * mm / s, 26.801_9 * mm / s, 0.50 * mm, "benchy-like nonzero speeds");
      Check (80.0 * mm / s, 250.0 * mm / s, 20.0 * mm / s, 5.0 * mm, "asymmetric decel");
      Check (0.0 * mm / s, 250.0 * mm / s, 0.0 * mm / s, 0.20 * mm, "short zero-end triangle");
   end Test_Optimal_Full_Profile_Short_Triangle_Distance_Closure;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V1_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      V_Bound_Bot : constant Velocity := 8.0 * Sm**4 / Cm**3;

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => V_Bound_Bot * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 1,
            Name        => "Case V1.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 2,
         Name        => "Case V1.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V1_1;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V1_2 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      V_Bound_Top : constant Velocity := 2.0 * Jm * (Jm / Sm + Sm / Cm)**2;
      V_Bound_Bot : constant Velocity := 8.0 * Sm**4 / Cm**3;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 1,
         Name        => "Case V1.2 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     =>
              V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 2,
            Name        => "Case V1.2 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot
           + (V_Bound_Top - V_Bound_Bot)
             * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 3,
         Name        => "Case V1.2 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V1_2;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V1_3 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      V_Bound_Top : constant Velocity := Am * (Am / Jm + Jm / Sm + Sm / Cm);
      V_Bound_Bot : constant Velocity := 2.0 * Jm * (Jm / Sm + Sm / Cm)**2;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 2,
         Name        => "Case V1.3 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     =>
              V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 3,
            Name        => "Case V1.3 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot
           + (V_Bound_Top - V_Bound_Bot)
             * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 4,
         Name        => "Case V1.3 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V1_3;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V1_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      V_Bound : constant Velocity := Am * (Am / Jm + Jm / Sm + Sm / Cm);
      Min_V   : constant Velocity := V_Bound;
      Max_V   : constant Velocity := V_Bound + 1.0 * mm / s;

      Check_Profile_For_Delta_V
        (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 3,
         Name        => "Case V1.4 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 4,
            Name        => "Case V1.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Delta_V_Case_V1_4;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V2_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.01 * mm / s**2;

      V_Bound_Bot : constant Velocity := 8.0 * Sm**4 / Cm**3;

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => V_Bound_Bot * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_2,
            Index       => 1,
            Name        => "Case V2.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 2,
         Name        => "Case V2.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V2_1;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V2_2 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.01 * mm / s**2;

      V_Bound_Top : constant Velocity := Am * (2.0 * (0.25 * Sm**2 / Cm**2 + Am / Sm)**0.5 + Sm / Cm);
      V_Bound_Bot : constant Velocity := 8.0 * Sm**4 / Cm**3;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 1,
         Name        => "Case V2.2 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     =>
              V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_2,
            Index       => 2,
            Name        => "Case V2.2 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot
           + (V_Bound_Top - V_Bound_Bot)
             * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 4,
         Name        => "Case V2.2 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V2_2;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V2_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.01 * mm / s**2;

      V_Bound : constant Velocity := Am * (2.0 * (0.25 * Sm**2 / Cm**2 + Am / Sm)**0.5 + Sm / Cm);
      Min_V   : constant Velocity := V_Bound;
      Max_V   : constant Velocity := V_Bound + 1.0 * mm / s;

      Check_Profile_For_Delta_V
        (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 2,
         Name        => "Case V2.4 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_2,
            Index       => 4,
            Name        => "Case V2.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Delta_V_Case_V2_4;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V3_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.001 * mm / s**2;

      V_Bound : constant Velocity := 8.0 * Cm * (0.5 * Am / Cm)**(4.0 / 3.0);

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => V_Bound * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_3,
            Index       => 1,
            Name        => "Case V3.1 (" & I'Image & ")",
            T           => T,
            Tie_Index   => (if I = N_Boundary_Intervals then 4 else 0));
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     => V_Bound * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_3,
         Index       => 4,
         Name        => "Case V3.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V3_1;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V3_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.001 * mm / s**2;

      V_Bound : constant Velocity := 8.0 * Cm * (0.5 * Am / Cm)**(4.0 / 3.0);
      Min_V   : constant Velocity := V_Bound;
      Max_V   : constant Velocity := V_Bound + 0.1 * mm / s;

      Check_Profile_For_Delta_V
        (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_3,
         Index       => 1,
         Name        => "Case V3.4 Boundary Low (I=0)",
         T           => T,
         Tie_Index   => 4);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_3,
            Index       => 4,
            Name        => "Case V3.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Delta_V_Case_V3_4;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V4_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 100.0 * mm / s**2;

      V_Bound_Bot : constant Velocity := 8.0 * Jm**2 / Cm;

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => V_Bound_Bot * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_4,
            Index       => 1,
            Name        => "Case V4.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 3,
         Name        => "Case V4.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V4_1;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V4_3 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 100.0 * mm / s**2;

      V_Bound_Top : constant Velocity := Am * (Am / Jm + 2.0 * (Jm / Cm)**0.5);
      V_Bound_Bot : constant Velocity := 8.0 * Jm**2 / Cm;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 1,
         Name        => "Case V4.3 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     =>
              V_Bound_Bot + (V_Bound_Top - V_Bound_Bot) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_4,
            Index       => 3,
            Name        => "Case V4.3 (" & I'Image & ")",
            T           => T,
            Tie_Index   => (if I = N_Boundary_Intervals then 4 else 0));
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     =>
           V_Bound_Bot
           + (V_Bound_Top - V_Bound_Bot)
             * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 4,
         Name        => "Case V4.3 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V4_3;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V4_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 100.0 * mm / s**2;

      V_Bound : constant Velocity := Am * (Am / Jm + 2.0 * (Jm / Cm)**0.5);
      Min_V   : constant Velocity := V_Bound;
      Max_V   : constant Velocity := V_Bound + 1.0 * mm / s;

      Check_Profile_For_Delta_V
        (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 3,
         Name        => "Case V4.4 Boundary Low (I=0)",
         T           => T,
         Tie_Index   => 4);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_4,
            Index       => 4,
            Name        => "Case V4.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Delta_V_Case_V4_4;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V5_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      V_Bound : constant Velocity := 8.0 * Cm * (0.5 * Am / Cm)**(4.0 / 3.0);

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => V_Bound * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_5,
            Index       => 1,
            Name        => "Case V5.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Delta_V
        (Delta_V     => V_Bound * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_5,
         Index       => 4,
         Name        => "Case V5.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Delta_V_Case_V5_1;

   procedure Test_Optimal_Profile_For_Delta_V_Case_V5_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      V_Bound : constant Velocity := 8.0 * Cm * (0.5 * Am / Cm)**(4.0 / 3.0);
      Min_V   : constant Velocity := V_Bound;
      Max_V   : constant Velocity := V_Bound + 0.1 * mm / s;

      Check_Profile_For_Delta_V
        (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_5,
         Index       => 1,
         Name        => "Case V5.4 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Delta_V
           (Delta_V     => Min_V + (Max_V - Min_V) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_5,
            Index       => 4,
            Name        => "Case V5.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Delta_V_Case_V5_4;

   procedure Test_Optimal_Profile_For_Distance_Case_D1_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P2    : constant Feedrate_Profile_Times := [Sm / Cm, 0.0 * s, 0.0 * s, 0.0 * s];
      Dist2 : constant Length := Fast_Distance_At_Max_Time (P2, Cm, Vs);

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist2 * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 1,
            Name        => "Case D1.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist2 * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 2,
         Name        => "Case D1.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D1_1;

   procedure Test_Optimal_Profile_For_Distance_Case_D1_2 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P3    : constant Feedrate_Profile_Times := [Sm / Cm, Jm / Sm - Sm / Cm, 0.0 * s, 0.0 * s];
      Dist3 : constant Length := Fast_Distance_At_Max_Time (P3, Cm, Vs);

      P2    : constant Feedrate_Profile_Times := [Sm / Cm, 0.0 * s, 0.0 * s, 0.0 * s];
      Dist2 : constant Length := Fast_Distance_At_Max_Time (P2, Cm, Vs);

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist2 + (Dist3 - Dist2) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 1,
         Name        => "Case D1.2 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist2 + (Dist3 - Dist2) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 2,
            Name        => "Case D1.2 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Vs,
         Dist2 + (Dist3 - Dist2) * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Am,
         Jm,
         Sm,
         Cm,
         Region_1,
         3,
         "Case D1.2 Boundary High (I=N+1)",
         T);
   end Test_Optimal_Profile_For_Distance_Case_D1_2;

   procedure Test_Optimal_Profile_For_Distance_Case_D1_3 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times := [Sm / Cm, Jm / Sm - Sm / Cm, Am / Jm - Jm / Sm - Sm / Cm, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      P3    : constant Feedrate_Profile_Times := [Sm / Cm, Jm / Sm - Sm / Cm, 0.0 * s, 0.0 * s];
      Dist3 : constant Length := Fast_Distance_At_Max_Time (P3, Cm, Vs);

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist3 + (Dist4 - Dist3) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 2,
         Name        => "Case D1.3 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist3 + (Dist4 - Dist3) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 3,
            Name        => "Case D1.3 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    =>
           Dist3 + (Dist4 - Dist3) * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 4,
         Name        => "Case D1.3 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D1_3;

   procedure Test_Optimal_Profile_For_Distance_Case_D1_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4   : constant Feedrate_Profile_Times := [Sm / Cm, Jm / Sm - Sm / Cm, Am / Jm - Jm / Sm - Sm / Cm, 0.0 * s];
      Dist : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      Min_Dist : constant Length := Dist;
      Max_Dist : constant Length := Dist + 10.0 * mm;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_1,
         Index       => 3,
         Name        => "Case D1.4 Boundary Low",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    =>
              Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_1,
            Index       => 4,
            Name        => "Case D1.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Distance_Case_D1_4;

   procedure Test_Optimal_Profile_For_Distance_Case_D2_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.01 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P2    : constant Feedrate_Profile_Times := [Sm / Cm, 0.0 * s, 0.0 * s, 0.0 * s];
      Dist2 : constant Length := Fast_Distance_At_Max_Time (P2, Cm, Vs);

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist2 * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_2,
            Index       => 1,
            Name        => "Case D2.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist2 * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 2,
         Name        => "Case D2.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D2_1;

   procedure Test_Optimal_Profile_For_Distance_Case_D2_2 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.01 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times :=
        [Sm / Cm, (0.25 * Sm**2 / Cm**2 + Am / Sm)**0.5 - 1.5 * Sm / Cm, 0.0 * s, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      P2    : constant Feedrate_Profile_Times := [Sm / Cm, 0.0 * s, 0.0 * s, 0.0 * s];
      Dist2 : constant Length := Fast_Distance_At_Max_Time (P2, Cm, Vs);

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist2 + (Dist4 - Dist2) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 1,
         Name        => "Case D2.2 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist2 + (Dist4 - Dist2) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_2,
            Index       => 2,
            Name        => "Case D2.2 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    =>
           Dist2 + (Dist4 - Dist2) * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 4,
         Name        => "Case D2.2 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D2_2;

   procedure Test_Optimal_Profile_For_Distance_Case_D2_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.01 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times :=
        [Sm / Cm, (0.25 * Sm**2 / Cm**2 + Am / Sm)**0.5 - 1.5 * Sm / Cm, 0.0 * s, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      Min_Dist : constant Length := Dist4;
      Max_Dist : constant Length := Dist4 + 10.0 * mm;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_2,
         Index       => 2,
         Name        => "Case D2.4 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    =>
              Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_2,
            Index       => 4,
            Name        => "Case D2.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Distance_Case_D2_4;

   procedure Test_Optimal_Profile_For_Distance_Case_D3_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.001 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times := [(0.5 * Am / Cm)**(1.0 / 3.0), 0.0 * s, 0.0 * s, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      for I in 0 .. N_Boundary_Intervals - 1 loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist4 * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_3,
            Index       => 1,
            Name        => "Case D3.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist4,
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_3,
         Index       => 1,
         Name        => "Case D3.1 Exact Boundary",
         T           => T);

      --  The case selection uses a strict > comparison. GNAT 16.2.1005 evaluates the dimensioned cube root in
      --  Long_Float, so the boundary distance itself stays in D3.1 and only the next distance above it selects D3.4.
      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Length'Adjacent (Dist4, Length'Last),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_3,
         Index       => 4,
         Name        => "Case D3.1 First Distance Above Boundary",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D3_1;

   procedure Test_Optimal_Profile_For_Distance_Case_D3_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1000.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 1.0 * mm / s**3;
      Am : constant Acceleration := 0.001 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times := [(0.5 * Am / Cm)**(1.0 / 3.0), 0.0 * s, 0.0 * s, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      Min_Dist : constant Length := Length'Adjacent (Dist4, Length'Last);
      Max_Dist : constant Length := Dist4 + 1.0 * mm;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist4,
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_3,
         Index       => 1,
         Name        => "Case D3.4 Exact Boundary",
         T           => T);

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    =>
              Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_3,
            Index       => 4,
            Name        => "Case D3.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Distance_Case_D3_4;

   procedure Test_Optimal_Profile_For_Distance_Case_D4_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 100.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P3    : constant Feedrate_Profile_Times := [(Jm / Cm)**0.5, 0.0 * s, 0.0 * s, 0.0 * s];
      Dist3 : constant Length := Fast_Distance_At_Max_Time (P3, Cm, Vs);

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist3 * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_4,
            Index       => 1,
            Name        => "Case D4.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist3 * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 3,
         Name        => "Case D4.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D4_1;

   procedure Test_Optimal_Profile_For_Distance_Case_D4_3 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 100.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times :=
        [(Jm / Cm)**0.5, 0.0 * s, Am / Jm - 2.0 * (Jm / Cm)**0.5, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      P3    : constant Feedrate_Profile_Times := [(Jm / Cm)**0.5, 0.0 * s, 0.0 * s, 0.0 * s];
      Dist3 : constant Length := Fast_Distance_At_Max_Time (P3, Cm, Vs);

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist3 + (Dist4 - Dist3) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 1,
         Name        => "Case D4.3 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist3 + (Dist4 - Dist3) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_4,
            Index       => 3,
            Name        => "Case D4.3 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    =>
           Dist3 + (Dist4 - Dist3) * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 4,
         Name        => "Case D4.3 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D4_3;

   procedure Test_Optimal_Profile_For_Distance_Case_D4_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 100.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4 : constant Feedrate_Profile_Times :=
        [(Jm / Cm)**0.5, 0.0 * s, Am / Jm - 2.0 * (Jm / Cm)**0.5, 0.0 * s];

      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      Min_Dist : constant Length := Dist4;
      Max_Dist : constant Length := Dist4 + 10.0 * mm;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_4,
         Index       => 3,
         Name        => "Case D4.4 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    =>
              Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_4,
            Index       => 4,
            Name        => "Case D4.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Distance_Case_D4_4;

   procedure Test_Optimal_Profile_For_Distance_Case_D5_1 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;

      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times := [(Am / (2.0 * Cm))**(1.0 / 3.0), 0.0 * s, 0.0 * s, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      for I in 0 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    => Dist4 * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_5,
            Index       => 1,
            Name        => "Case D5.1 (" & I'Image & ")",
            T           => T);
      end loop;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Dist4 * (Dimensionless (N_Boundary_Intervals + 1) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_5,
         Index       => 4,
         Name        => "Case D5.1 Boundary High (I=N+1)",
         T           => T);
   end Test_Optimal_Profile_For_Distance_Case_D5_1;

   procedure Test_Optimal_Profile_For_Distance_Case_D5_4 (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Cm : constant Crackle := 1.0 * mm / s**5;
      Sm : constant Snap := 10.0 * mm / s**4;
      Jm : constant Jerk := 10.0 * mm / s**3;
      Am : constant Acceleration := 10.0 * mm / s**2;
      Vs : constant Velocity := 0.0 * mm / s;

      P4    : constant Feedrate_Profile_Times := [(Am / (2.0 * Cm))**(1.0 / 3.0), 0.0 * s, 0.0 * s, 0.0 * s];
      Dist4 : constant Length := Fast_Distance_At_Max_Time (P4, Cm, Vs);

      Min_Dist : constant Length := Dist4;
      Max_Dist : constant Length := Dist4 + 1.0 * mm;

      Check_Profile_For_Distance
        (Start_Vel   => Vs,
         Distance    => Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (0) / Dimensionless (N_Boundary_Intervals)),
         Max_Accel   => Am,
         Max_Jerk    => Jm,
         Max_Snap    => Sm,
         Max_Crackle => Cm,
         Region      => Region_5,
         Index       => 1,
         Name        => "Case D5.4 Boundary Low (I=0)",
         T           => T);

      for I in 1 .. N_Boundary_Intervals loop
         Check_Profile_For_Distance
           (Start_Vel   => Vs,
            Distance    =>
              Min_Dist + (Max_Dist - Min_Dist) * (Dimensionless (I) / Dimensionless (N_Boundary_Intervals)),
            Max_Accel   => Am,
            Max_Jerk    => Jm,
            Max_Snap    => Sm,
            Max_Crackle => Cm,
            Region      => Region_5,
            Index       => 4,
            Name        => "Case D5.4 (" & I'Image & ")",
            T           => T);
      end loop;
   end Test_Optimal_Profile_For_Distance_Case_D5_4;

   procedure Test_Workspace_Bounds (T : in out Trendy_Test.Operation'Class) is
      Params     : Kinematic_Parameters :=
        (Bounds =>
           (Kind    => Circular_Workspace,
            Lower_Z => -100.0 * mm,
            Upper_Z => 100.0 * mm,
            Lower_E => -100.0 * mm,
            Upper_E => 100.0 * mm,
            Radius  => 50.0 * mm),
         others => <>);
      Arc_Center : constant Position := [X_Axis => 40.0 * mm, others => 0.0 * mm];
      Arc_Start  : constant Position := [X_Axis => 40.0 * mm, Y_Axis => -20.0 * mm, others => 0.0 * mm];
      Arc_Finish : constant Position := [X_Axis => 40.0 * mm, Y_Axis => 20.0 * mm, others => 0.0 * mm];
   begin
      T.Register;
      T.Assert (Position_Is_In_Bounds ([others => 0.0 * mm], Params), "workspace centre should be in bounds");
      T.Assert
        (Position_Is_In_Bounds ([X_Axis => 50.0 * mm, others => 0.0 * mm], Params),
         "circle boundary should be in bounds");
      T.Assert
        (not Position_Is_In_Bounds ([X_Axis => 50.0 * mm, Y_Axis => 50.0 * mm, others => 0.0 * mm], Params),
         "circle bounding-box corner should be out of bounds");
      T.Assert
        (not Helix_Is_In_Bounds (Arc_Start, Arc_Finish, Arc_Center, Clockwise => False, Params => Params),
         "arc whose midpoint leaves the circle should be out of bounds");
      T.Assert
        (Helix_Is_In_Bounds (Arc_Start, Arc_Finish, Arc_Center, Clockwise => True, Params => Params),
         "arc travelling through the near side should remain in bounds");

      Params.Bounds :=
        (Kind    => Rectangular_Workspace,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm,
         Lower_X => -40.0 * mm,
         Upper_X => 60.0 * mm,
         Lower_Y => -55.0 * mm,
         Upper_Y => 45.0 * mm);
      T.Assert
        (not Helix_Is_In_Bounds
               ([X_Axis => 50.0 * mm, Y_Axis => -20.0 * mm, others => 0.0 * mm],
                [X_Axis => 50.0 * mm, Y_Axis => -20.0 * mm, others => 0.0 * mm],
                [X_Axis => 50.0 * mm, others => 0.0 * mm],
                Clockwise => False,
                Params    => Params),
         "full circle should be checked between its coincident endpoints");

      --  The radii of these endpoints differ by just under Helix_Radius_Tolerance as the planner rounds them, but by
      --  just over it when each radius is computed from offsets scaled to their larger component. The planner
      --  executes an arc reaching beyond both endpoints, so the bounds check must not accept the line fallback.
      Params.Bounds :=
        (Kind    => Rectangular_Workspace,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm,
         Lower_X => -83.0 * mm,
         Upper_X => 83.0 * mm,
         Lower_Y => -43.0 * mm,
         Upper_Y => 43.0 * mm);
      declare
         Start  : constant Position :=
           [X_Axis => 82.78537619843344 * mm, Y_Axis => 41.93548554555017 * mm, others => 0.0 * mm];
         Finish : constant Position :=
           [X_Axis => -82.28881189318571 * mm, Y_Axis => -42.90169091151138 * mm, others => 0.0 * mm];
         Center : constant Position := [others => 0.0 * mm];
         Arc    : constant Helix_Arc := Executed_Helix_Arc (Start, Finish, Center, Clockwise => False);
      begin
         T.Assert
           (Position_Is_In_Bounds (Start, Params) and then Position_Is_In_Bounds (Finish, Params),
            "near-tolerance arc endpoints should be in bounds");
         T.Assert
           (Arc.Is_Arc and then abs (Arc.Radius - 92.80088070841353 * mm) < 1.0E-9 * mm,
            "near-tolerance radius mismatch should be executed as an arc");
         T.Assert
           (not Helix_Is_In_Bounds (Start, Finish, Center, Clockwise => False, Params => Params),
            "near-tolerance arc leaving the workspace should be out of bounds");
      end;

      --  An endpoint on the centre has no phase, so the planner executes the line instead. The finish can be on the
      --  centre while the radii agree when the start is within Helix_Radius_Tolerance of it.
      declare
         Center    : constant Position := [X_Axis => 5.0E-7 * mm, others => 0.0 * mm];
         Near      : constant Position := [Z_Axis => 1.0 * mm, others => 0.0 * mm];
         Far       : constant Position := [X_Axis => 10.0 * mm, Z_Axis => 1.0 * mm, others => 0.0 * mm];
         On_Centre : constant Position := [Center with delta Z_Axis => 2.0 * mm];
      begin
         for Clockwise in Boolean loop
            T.Assert
              (not Executed_Helix_Arc (On_Centre, Far, Center, Clockwise).Is_Arc,
               "helix starting on its centre should be executed as a line");
            T.Assert
              (Helix_Is_In_Bounds (On_Centre, Far, Center, Clockwise, Params),
               "in-bounds helix starting on its centre should be checked as a line");
            T.Assert
              (not Executed_Helix_Arc (Near, On_Centre, Center, Clockwise).Is_Arc,
               "helix finishing on its centre should be executed as a line");
            T.Assert
              (Helix_Is_In_Bounds (Near, On_Centre, Center, Clockwise, Params),
               "in-bounds helix finishing on its centre should be checked as a line");
         end loop;
      end;

      --  Cos (Pi / 2), Cos (-Pi / 2) and Sin (Pi) round to about 1.0E-16 rather than zero, so evaluating the complete
      --  point at a cardinal phase places it just beyond a centre that is on Upper_X or Upper_Y. Only the coordinate
      --  along the cardinal direction is extreme there.
      Params.Bounds :=
        (Kind    => Rectangular_Workspace,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm,
         Lower_X => -200.0 * mm,
         Upper_X => 0.0 * mm,
         Lower_Y => -200.0 * mm,
         Upper_Y => 200.0 * mm);
      declare
         Center : constant Position := [others => 0.0 * mm];
         Top    : constant Position := [Y_Axis => 50.0 * mm, others => 0.0 * mm];
         Bottom : constant Position := [Y_Axis => -50.0 * mm, others => 0.0 * mm];
         Left   : constant Position := [X_Axis => -50.0 * mm, others => 0.0 * mm];
         Right  : constant Position := [X_Axis => 50.0 * mm, others => 0.0 * mm];
      begin
         T.Assert
           (Helix_Is_In_Bounds (Top, Bottom, Center, Clockwise => False, Params => Params),
            "left half-circle from its top with its centre on Upper_X should be in bounds");
         T.Assert
           (Helix_Is_In_Bounds (Bottom, Top, Center, Clockwise => True, Params => Params),
            "left half-circle from its bottom with its centre on Upper_X should be in bounds");
         T.Assert
           (not Helix_Is_In_Bounds (Top, Bottom, Center, Clockwise => True, Params => Params),
            "right half-circle with its centre on Upper_X should be out of bounds");

         Params.Bounds.Upper_X := 200.0 * mm;
         Params.Bounds.Upper_Y := 0.0 * mm;
         T.Assert
           (Helix_Is_In_Bounds (Left, Right, Center, Clockwise => False, Params => Params),
            "lower half-circle with its centre on Upper_Y should be in bounds");
         T.Assert
           (not Helix_Is_In_Bounds (Left, Right, Center, Clockwise => True, Params => Params),
            "upper half-circle with its centre on Upper_Y should be out of bounds");
      end;

      --  On a nonzero bound, the error survives rounding once the radius is large enough relative to the bound.
      Params.Bounds :=
        (Kind    => Rectangular_Workspace,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm,
         Lower_X => -100.0 * mm,
         Upper_X => 235.0 * mm,
         Lower_Y => -100.0 * mm,
         Upper_Y => 300.0 * mm);
      declare
         Center : constant Position := [X_Axis => 235.0 * mm, others => 0.0 * mm];
         Start  : constant Position := [X_Axis => 235.0 * mm, Y_Axis => 300.0 * mm, others => 0.0 * mm];
         Finish : constant Position := [X_Axis => -65.0 * mm, others => 0.0 * mm];
      begin
         T.Assert
           (Helix_Is_In_Bounds (Start, Finish, Center, Clockwise => False, Params => Params),
            "large arc starting on Upper_X above its centre should be in bounds");
      end;

      --  Points computed from the centre and the radius round differently from the commanded endpoints, so where an
      --  arc only touches a bound they can land just beyond it. Here Center + Radius rounds above Upper_X at phase 0.
      Params.Bounds :=
        (Kind    => Rectangular_Workspace,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm,
         Lower_X => -1000.0 * mm,
         Upper_X => 123.374 * mm,
         Lower_Y => -1000.0 * mm,
         Upper_Y => 1000.0 * mm);
      declare
         Center : constant Position := [X_Axis => -374.529 * mm, others => 0.0 * mm];
         On_X   : constant Position := [X_Axis => 123.374 * mm, others => 0.0 * mm];
         Above  : constant Position := [X_Axis => -374.529 * mm, Y_Axis => 497.903 * mm, others => 0.0 * mm];
      begin
         T.Assert
           (Helix_Is_In_Bounds (On_X, Above, Center, Clockwise => False, Params => Params),
            "arc starting on Upper_X at its largest X should be in bounds");
         T.Assert
           (Helix_Is_In_Bounds (Above, On_X, Center, Clockwise => True, Params => Params),
            "arc finishing on Upper_X at its largest X should be in bounds");
      end;

      --  The centre that G3 X200 Y-0.107 R99.249 gives from (6.479, 1.917). The two radii agree only to rounding, so
      --  projecting the finish onto the start radius moves it just beyond Upper_X.
      Params.Bounds :=
        (Kind    => Rectangular_Workspace,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm,
         Lower_X => 0.0 * mm,
         Upper_X => 200.0 * mm,
         Lower_Y => -100.0 * mm,
         Upper_Y => 100.0 * mm);
      T.Assert
        (Helix_Is_In_Bounds
           ([X_Axis => 6.479 * mm, Y_Axis => 1.917 * mm, others => 0.0 * mm],
            [X_Axis => 200.0 * mm, Y_Axis => -0.107 * mm, others => 0.0 * mm],
            [X_Axis => 103.4702329549391 * mm, Y_Axis => 22.96610285215825 * mm, others => 0.0 * mm],
            Clockwise => False,
            Params    => Params),
         "radius-form arc finishing on Upper_X should be in bounds");

      --  A real excursion is still rejected, however small it is next to the radius.
      Params.Bounds.Upper_X := 50.0 * mm - 1.0E-9 * mm;
      T.Assert
        (not Helix_Is_In_Bounds
               ([Y_Axis => 50.0 * mm, others => 0.0 * mm],
                [Y_Axis => -50.0 * mm, others => 0.0 * mm],
                [others => 0.0 * mm],
                Clockwise => True,
                Params    => Params),
         "arc reaching 1.0E-9 mm beyond Upper_X should be out of bounds");

      --  This arc touches the workspace circle at (-30, 40), where the point computed from its phase rounds outside.
      Params.Bounds :=
        (Kind    => Circular_Workspace,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm,
         Radius  => 50.0 * mm);
      declare
         Center : constant Position := [X_Axis => -9.0 * mm, Y_Axis => 12.0 * mm, others => 0.0 * mm];
         Start  : constant Position := [X_Axis => 26.0 * mm, Y_Axis => 12.0 * mm, others => 0.0 * mm];
         Finish : constant Position := [X_Axis => -9.0 * mm, Y_Axis => -23.0 * mm, others => 0.0 * mm];
      begin
         T.Assert
           (Helix_Is_In_Bounds (Start, Finish, Center, Clockwise => False, Params => Params),
            "arc touching the workspace circle from inside should be in bounds");
         Params.Bounds.Radius := 50.0 * mm - 1.0E-9 * mm;
         T.Assert
           (not Helix_Is_In_Bounds (Start, Finish, Center, Clockwise => False, Params => Params),
            "arc reaching 1.0E-9 mm beyond the workspace circle should be out of bounds");
      end;
   end Test_Workspace_Bounds;

   procedure Test_Helix_Radius_Range (T : in out Trendy_Test.Operation'Class) is
      Center : constant Position := [others => 0.0 * mm];

      procedure Check_Scale (Scale : Length);

      procedure Check_Scale (Scale : Length) is
         On_X  : constant Position := [X_Axis => Scale, others => 0.0 * mm];
         On_Y  : constant Position := [Y_Axis => Scale, others => 0.0 * mm];
         Mixed : constant Position := [X_Axis => 3.0 * Scale, Y_Axis => -4.0 * Scale, others => 0.0 * mm];
         Arc   : constant Helix_Arc := Executed_Helix_Arc (On_X, On_Y, Center, Clockwise => False);
      begin
         T.Assert (Helix_Radius (On_X, Center) = Scale, "radius of an X offset of" & Scale'Image & " should be exact");
         T.Assert
           (abs (Helix_Radius (Mixed, Center) - 5.0 * Scale) <= 4.0 * Dimensionless'Model_Epsilon * 5.0 * Scale,
            "radius of a 3-4-5 offset at" & Scale'Image & " should be accurate");
         T.Assert
           (Arc.Is_Arc
            and then Arc.Radius = Scale
            and then abs (Arc.Theta_Delta - 0.5 * Ada.Numerics.Pi) <= 1.0E-12,
            "quarter circle of radius" & Scale'Image & " should be executed as an arc");
      end Check_Scale;

      Samples : constant array (Positive range <>) of Position :=
        [[X_Axis => 82.78537619843344 * mm, Y_Axis => 41.93548554555017 * mm, others => 0.0 * mm],
         [X_Axis => -82.28881189318571 * mm, Y_Axis => -42.90169091151138 * mm, others => 0.0 * mm],
         [X_Axis => 1.0E-140 * mm, Y_Axis => -3.0E-150 * mm, others => 0.0 * mm],
         [X_Axis => -7.0E140 * mm, Y_Axis => 2.0E150 * mm, others => 0.0 * mm]];
   begin
      T.Register;

      --  Squaring these offsets underflows or overflows, although each radius is representable.
      Check_Scale (1.0E-200 * mm);
      Check_Scale (1.0E200 * mm);

      --  Elsewhere, a radius is rounded exactly as the unscaled expression, so existing arcs are unchanged.
      for Sample of Samples loop
         T.Assert
           (Helix_Radius (Sample, Center) = (Sample (X_Axis)**2 + Sample (Y_Axis)**2)**0.5,
            "radius of" & Sample (X_Axis)'Image & "," & Sample (Y_Axis)'Image & " should match the unscaled radius");
      end loop;
   end Test_Helix_Radius_Range;

   procedure Test_Mixed_Derivative_Time_Scale (T : in out Trendy_Test.Operation'Class) is
      Params : Kinematic_Parameters := (others => <>);
      Bounds : Unit_Speed_Axial_Derivative_Bounds := (others => <>);
      Peaks  : Scalar_Derivative_Limits;
      Scale  : Dimensionless;
   begin
      T.Register;
      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E-100 * mm / s**5];
      Bounds.Velocity (X_Axis) := 1.0;
      for Degree in 1 .. 4 loop
         Peaks := (0.0 * mm / s**2, 0.0 * mm / s**3, 0.0 * mm / s**4, 0.0 * mm / s**5);
         case Degree is
            when 1      =>
               Peaks.Acceleration_Max := 1.0E100 * mm / s**2;

            when 2      =>
               Peaks.Jerk_Max := 1.0E200 * mm / s**3;

            when 3      =>
               Peaks.Snap_Max := 1.0E300 * mm / s**4;

            when 4      =>
               Peaks.Crackle_Max := 1.0E300 * mm / s**5;

            when others =>
               null;
         end case;
         Scale := Mixed_Derivative_Time_Scale (Params, Bounds, 1.0 * mm / s, Peaks);
         T.Assert
           (Scale > 0.998 * 1.0E-100 and then Scale <= 1.0E-100,
            "Fixed-delta-V scaling preserves tiny roots without overflowing coefficient ratios");
      end loop;
      Peaks := (0.0 * mm / s**2, 0.0 * mm / s**3, 0.0 * mm / s**4, 0.0 * mm / s**5);
      Bounds.Acceleration (X_Axis) := 1.0 / mm;
      Scale := Mixed_Derivative_Time_Scale (Params, Bounds, 1.0 * mm / s, Peaks);
      T.Assert (Scale > 0.0, "A zero-derivative coast can exhaust the fixed curvature budget");
      Scale := Mixed_Derivative_Time_Scale (Params, Bounds, 2.0 * mm / s, Peaks);
      T.Assert (Scale = 0.0, "Stretching time cannot repair an excessive fixed speed");
      Peaks.Acceleration_Max := 1.0 * mm / s**2;
      Scale := Mixed_Derivative_Time_Scale (Params, Bounds, 1.0 * mm / s, Peaks);
      T.Assert (Scale = 0.0, "No positive ramp is certified when curvature exhausts the acceleration budget");
   end Test_Mixed_Derivative_Time_Scale;

   procedure Test_Mixed_Derivative_Time_Scale_Exponent_Range (T : in out Trendy_Test.Operation'Class) is
      Params : Kinematic_Parameters;
      Bounds : Unit_Speed_Axial_Derivative_Bounds;
      Peaks  : Scalar_Derivative_Limits := (1.0E300 * mm / s**2, 0.0 * mm / s**3, 0.0 * mm / s**4, 0.0 * mm / s**5);
      Scale  : Dimensionless;
   begin
      T.Register;

      Params.Axial_Velocity_Maxes := [others => 1.0E100 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E100 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0E100 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0E100 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0E100 * mm / s**5];
      Bounds.Velocity (E_Axis) := 1.0E100;

      --  The acceleration coefficient is 1e400, but its limiting scale 1e100 / 1e400 is representable.
      Scale := Mixed_Derivative_Time_Scale (Params, Bounds, 1.0 * mm / s, Peaks);
      T.Assert
        (abs (Scale / 1.0E-300 - 0.999) <= 1.0E-12,
         "An overflowing time-polynomial coefficient must retain its representable positive scale");

      Bounds.Velocity (X_Axis) := 1.0;
      Bounds.Velocity (E_Axis) := 1.0E-200;
      Peaks.Acceleration_Max := 1.0E-200 * mm / s**2;
      Params.Axial_Acceleration_Maxes (E_Axis) := 0.0 * mm / s**2;
      --  The E acceleration coefficient is positive (1e-400), even though a Dimensionless product rounds
      --  to zero. Losing that coefficient would incorrectly certify a positive ramp against a zero budget.
      Scale := Mixed_Derivative_Time_Scale (Params, Bounds, 1.0 * mm / s, Peaks);
      T.Assert (Scale = 0.0, "An underflowing positive coefficient must still consume derivative budget");
   end Test_Mixed_Derivative_Time_Scale_Exponent_Range;

   procedure Test_Mixed_Derivative_Dimensionless_Path (T : in out Trendy_Test.Operation'Class) is
      Params           : Kinematic_Parameters;
      Bounds           : Unit_Speed_Axial_Derivative_Bounds;
      Peaks            : Scalar_Derivative_Limits;
      type Sample_State is mod 2**32;
      State            : Sample_State := 13;
      Positive_Results : Natural := 0;

      function Sample (Wide : Boolean) return Dimensionless;
      procedure Compare (Speed : Velocity);

      function Sample (Wide : Boolean) return Dimensionless is
         type Exponent_Array is array (Natural range 0 .. 6) of Integer;
         Edges    : constant Exponent_Array := [-65, -64, -63, 0, 63, 64, 65];
         Exponent : Integer;
      begin
         State := State * 1_664_525 + 1_013_904_223;
         if State mod 11 = 0 then
            return 0.0;
         end if;
         Exponent := (if Wide then Edges (Natural (State mod 7)) else Integer (State mod 33) - 16);
         return Dimensionless'Scaling (0.5 + Dimensionless ((State / 256) mod 1024) / 2048.0, Exponent);
      end Sample;

      procedure Compare (Speed : Velocity) is
         Fast_Cache, Scaled_Cache : Mixed_Derivative_Cache;
         Actual, Expected         : Dimensionless;
      begin
         --  A zero-speed coast fills every axis without exhausting any positive derivative budget.
         Actual :=
           Mixed_Derivative_Time_Scale
             (Params,
              Bounds,
              0.0 * mm / s,
              (0.0 * mm / s**2, 0.0 * mm / s**3, 0.0 * mm / s**4, 0.0 * mm / s**5),
              Fast_Cache);
         T.Assert (Actual = 0.999, "A zero-speed coast fills the coefficient cache");
         Scaled_Cache := Fast_Cache;
         --  Exercise the scaled solve as an independent reference, including its scaled products.
         Scaled_Cache.Dimensionless_Axes := [others => False];
         for Iteration in 1 .. 3 loop
            Actual :=
              Mixed_Derivative_Time_Scale (Params, Bounds, Speed / Dimensionless (Iteration), Peaks, Fast_Cache);
            Expected :=
              Mixed_Derivative_Time_Scale (Params, Bounds, Speed / Dimensionless (Iteration), Peaks, Scaled_Cache);
            T.Assert (Actual = Expected, "Native and scaled time certificates must agree exactly");
            T.Assert (Actual in 0.0 .. 1.0, "The inverse time stretch remains bounded");
            if Actual > 0.0 and then Actual < 0.999 then
               Positive_Results := @ + 1;
            end if;
         end loop;
      end Compare;
   begin
      T.Register;
      Params.Axial_Velocity_Maxes := [others => 2.0**64 * mm / s];
      for Case_Index in 1 .. 1000 loop
         declare
            Wide  : constant Boolean := Case_Index mod 2 = 0;
            Speed : Velocity;
         begin
            Params.Axial_Acceleration_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**2];
            Params.Axial_Jerk_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**3];
            Params.Axial_Snap_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**4];
            Params.Axial_Crackle_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**5];
            Bounds.Velocity := [for Axis in Axis_Name => Sample (Wide)];
            Bounds.Acceleration := [for Axis in Axis_Name => Sample (Wide) / mm];
            Bounds.Jerk := [for Axis in Axis_Name => Sample (Wide) / mm**2];
            Bounds.Snap := [for Axis in Axis_Name => Sample (Wide) / mm**3];
            Bounds.Crackle := [for Axis in Axis_Name => Sample (Wide) / mm**4];
            Peaks :=
              (Sample (Wide) * mm / s**2,
               Sample (Wide) * mm / s**3,
               Sample (Wide) * mm / s**4,
               Sample (Wide) * mm / s**5);
            Speed := Constant_Speed_Axial_Ceiling (Params, Bounds, 1.0 * mm / s, Safety => 0.25);
            Compare (Speed);
         end;
      end loop;
      T.Assert (Positive_Results > 1000, "The comparison exercises limiting polynomials, not just rejected speeds");

      --  Exact factor boundaries and roots on either side of the native search cutoff. Reusing the cache
      --  at successively smaller speeds also exercises fallback after an earlier constraint reduced the scale.
      Params.Axial_Acceleration_Maxes := [others => 0.5 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0 * mm / s**5];
      Bounds := (Velocity => [X_Axis => 2.0**63, others => 0.0], others => <>);
      Peaks := (2.0**64 * mm / s**2, 1.0 * mm / s**3, 1.0 * mm / s**4, 1.0 * mm / s**5);
      Compare (1.0 * mm / s);
      Params.Axial_Acceleration_Maxes (X_Axis) := Acceleration'Adjacent (0.5 * mm / s**2, 0.0 * mm / s**2);
      Compare (1.0 * mm / s);
      Params.Axial_Acceleration_Maxes (X_Axis) := 2.0**(-64) * mm / s**2;
      Compare (1.0 * mm / s);
      Peaks.Acceleration_Max := Dimensionless'Adjacent (2.0**64, Dimensionless'Last) * mm / s**2;
      Compare (1.0 * mm / s);

      --  Cancellation in the residual and fixed curvature that exactly exhausts or exceeds its budget.
      Params.Axial_Acceleration_Maxes := [others => 1.0 * mm / s**2];
      Bounds :=
        (Velocity     => [X_Axis => 1.0, others => 0.0],
         Acceleration => [X_Axis => 1.0 / mm, others => 0.0 / mm],
         others       => <>);
      Peaks := (1.0 * mm / s**2, 0.0 * mm / s**3, 0.0 * mm / s**4, 0.0 * mm / s**5);
      Compare (Dimensionless'Adjacent (1.0, 0.0) * mm / s);
      Compare (1.0 * mm / s);
      Compare (Dimensionless'Adjacent (1.0, 2.0) * mm / s);
      Bounds.Acceleration := [others => 0.0 / mm];
      Params.Axial_Acceleration_Maxes := [others => 0.0 * mm / s**2];
      Compare (1.0 * mm / s);
      Params.Axial_Acceleration_Maxes := [others => 2.0**(-64) * mm / s**2];
      Bounds.Velocity (X_Axis) := 2.0**(-64);
      Peaks.Acceleration_Max := 2.0**(-64) * mm / s**2;
      Compare (1.0 * mm / s);
      Bounds.Velocity (X_Axis) := Dimensionless'Adjacent (2.0**(-64), 0.0);
      Compare (1.0 * mm / s);
      Bounds.Velocity (X_Axis) := Dimensionless'Adjacent (2.0**64, 0.0);
      Compare (1.0 * mm / s);
      Bounds.Velocity (X_Axis) := 2.0**64;
      Compare (1.0 * mm / s);

      --  Exercise the smallest nonzero products, then the largest fixed terms before budget rejection.
      Params.Axial_Jerk_Maxes := [others => 2.0**(-64) * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 2.0**(-64) * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 2.0**(-64) * mm / s**5];
      Bounds :=
        (Velocity     => [others => 2.0**(-64)],
         Acceleration => [others => 2.0**(-64) / mm],
         Jerk         => [others => 2.0**(-64) / mm**2],
         Snap         => [others => 2.0**(-64) / mm**3],
         Crackle      => [others => 2.0**(-64) / mm**4]);
      Peaks := (2.0**(-64) * mm / s**2, 2.0**(-64) * mm / s**3, 2.0**(-64) * mm / s**4, 2.0**(-64) * mm / s**5);
      Compare (2.0**(-64) * mm / s);
      Params.Axial_Acceleration_Maxes := [others => 2.0**63 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 2.0**63 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 2.0**63 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 2.0**63 * mm / s**5];
      Bounds :=
        (Velocity     => [others => 0.0],
         Acceleration => [others => 2.0**63 / mm],
         Jerk         => [others => 2.0**63 / mm**2],
         Snap         => [others => 2.0**63 / mm**3],
         Crackle      => [others => 2.0**63 / mm**4]);
      Peaks := (2.0**64 * mm / s**2, 2.0**64 * mm / s**3, 2.0**64 * mm / s**4, 2.0**64 * mm / s**5);
      Compare (2.0**64 * mm / s);
   end Test_Mixed_Derivative_Dimensionless_Path;

   procedure Test_Mixed_Derivative_Plain_Limits (T : in out Trendy_Test.Operation'Class) is
      Params          : Kinematic_Parameters;
      Bounds          : Unit_Speed_Axial_Derivative_Bounds;
      type Sample_State is mod 2**32;
      State           : Sample_State := 29;
      Reduced_Results : Natural := 0;

      function Sample (Wide : Boolean) return Dimensionless;
      procedure Compare (Speed : Velocity);

      function Sample (Wide : Boolean) return Dimensionless is
         type Exponent_Array is array (Natural range 0 .. 6) of Integer;
         Edges    : constant Exponent_Array := [-65, -64, -63, 0, 63, 64, 65];
         Exponent : Integer;
      begin
         State := State * 1_664_525 + 1_013_904_223;
         if State mod 11 = 0 then
            return 0.0;
         end if;
         Exponent := (if Wide then Edges (Natural (State mod 7)) else Integer (State mod 17) - 8);
         return Dimensionless'Scaling (0.5 + Dimensionless ((State / 256) mod 1024) / 2048.0, Exponent);
      end Sample;

      procedure Compare (Speed : Velocity) is
         Fast_Cache, Scaled_Cache : Mixed_Derivative_Cache;
         Actual, Expected         : Mixed_Derivative_Limit_Result;
      begin
         --  At rest no fixed term can exceed its limit, so every axis is reached and fills its cache entry.
         Actual := Mixed_Derivative_Limits (Params, Bounds, 0.0 * mm / s, 0.999, (others => <>), Fast_Cache);
         T.Assert (Actual.Valid, "A path at rest has valid limits");
         Scaled_Cache := Fast_Cache;
         --  Exercise the scaled solve as an independent reference.
         Scaled_Cache.Plain_Limit_Axes := [others => False];
         for Iteration in 1 .. 3 loop
            Actual :=
              Mixed_Derivative_Limits
                (Params, Bounds, Speed / Dimensionless (Iteration), 0.999, (others => <>), Fast_Cache);
            Expected :=
              Mixed_Derivative_Limits
                (Params, Bounds, Speed / Dimensionless (Iteration), 0.999, (others => <>), Scaled_Cache);
            T.Assert (Actual = Expected, "Plain and scaled limit solves must agree exactly");
            if Actual.Valid
              and then Actual.Limits.Acceleration_Max > 0.0 * mm / s**2
              and then Actual.Limits.Acceleration_Max < 1.0E99 * mm / s**2
            then
               Reduced_Results := @ + 1;
            end if;
         end loop;
      end Compare;
   begin
      T.Register;
      Params.Axial_Velocity_Maxes := [others => 2.0**64 * mm / s];
      for Case_Index in 1 .. 1000 loop
         declare
            Wide : constant Boolean := Case_Index mod 4 = 0;
         begin
            Params.Axial_Acceleration_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**2];
            Params.Axial_Jerk_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**3];
            Params.Axial_Snap_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**4];
            Params.Axial_Crackle_Maxes := [others => Dimensionless'Max (2.0**(-64), Sample (Wide)) * mm / s**5];
            Bounds.Velocity := [for Axis in Axis_Name => Sample (Wide)];
            Bounds.Acceleration := [for Axis in Axis_Name => Sample (Wide) / mm];
            Bounds.Jerk := [for Axis in Axis_Name => Sample (Wide) / mm**2];
            Bounds.Snap := [for Axis in Axis_Name => Sample (Wide) / mm**3];
            Bounds.Crackle := [for Axis in Axis_Name => Sample (Wide) / mm**4];
            Compare (Constant_Speed_Axial_Ceiling (Params, Bounds, 1.0 * mm / s, Safety => 0.25));
            Compare (Constant_Speed_Axial_Ceiling (Params, Bounds, 1.0 * mm / s, Safety => 1.0));
         end;
      end loop;
      T.Assert (Reduced_Results > 1000, "The comparison exercises limiting budgets, not just rejected speeds");

      --  A remainder which cancels to nothing, and limits which are exactly exhausted.
      Params.Axial_Acceleration_Maxes := [others => 1.0 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 1.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 1.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1.0 * mm / s**5];
      Bounds :=
        (Velocity     => [X_Axis => 1.0, others => 0.0],
         Acceleration => [X_Axis => 1.0 / mm, others => 0.0 / mm],
         Jerk         => [X_Axis => 1.0 / mm**2, others => 0.0 / mm**2],
         Snap         => [X_Axis => 1.0 / mm**3, others => 0.0 / mm**3],
         Crackle      => [X_Axis => 1.0 / mm**4, others => 0.0 / mm**4]);
      Compare (Dimensionless'Adjacent (1.0, 0.0) * mm / s);
      Compare (1.0 * mm / s);
      Compare (0.5 * mm / s);
   end Test_Mixed_Derivative_Plain_Limits;

   procedure Test_Mixed_Derivative_Normalization (T : in out Trendy_Test.Operation'Class) is
      function Limit_For (Factor : Dimensionless) return Dimensionless;

      function Limit_For (Factor : Dimensionless) return Dimensionless is
         Params : Kinematic_Parameters := (others => <>);
         Bounds : Unit_Speed_Axial_Derivative_Bounds := (others => <>);
         Peaks  : constant Scalar_Derivative_Limits :=
           (1.0 * mm / s**2, 1.0 * mm / s**3, 1.0 * mm / s**4, 1.0 * mm / s**5);
      begin
         Params.Axial_Velocity_Maxes := [others => 2.0 * Factor * mm / s];
         Params.Axial_Acceleration_Maxes := [others => 2.0 * Factor * mm / s**2];
         Params.Axial_Jerk_Maxes := [others => 2.0 * Factor * mm / s**3];
         Params.Axial_Snap_Maxes := [others => 2.0 * Factor * mm / s**4];
         Params.Axial_Crackle_Maxes := [others => 2.0 * Factor * mm / s**5];
         Bounds.Velocity (X_Axis) := Factor;
         Bounds.Acceleration (X_Axis) := Factor / mm;
         Bounds.Jerk (X_Axis) := Factor / mm**2;
         Bounds.Snap (X_Axis) := Factor / mm**3;
         Bounds.Crackle (X_Axis) := Factor / mm**4;
         return Mixed_Derivative_Time_Scale (Params, Bounds, 1.0 * mm / s, Peaks);
      end Limit_For;

      Reference : constant Dimensionless := Limit_For (1.0);
      type Exponents is array (Positive range <>) of Integer;
      type Fractions is array (Positive range <>) of Dimensionless;
   begin
      T.Register;
      T.Assert (Reference > 0.0 and then Reference < 1.0, "Normalization reference exercises a limiting polynomial");
      --  Multiplying every coefficient and its budget by the same positive number cannot change the feasible
      --  time scale. Exercise subnormals, large exponents, and both sides of mantissa normalization boundaries.
      for Exponent of Exponents'[-1070, -1000, -100, -54, -53, -1, 0, 1, 52, 53, 100, 999, 1000] loop
         for Fraction of Fractions'[0.5, Dimensionless'Adjacent (0.5, 1.0), 0.75, Dimensionless'Adjacent (1.0, 0.0)]
         loop
            declare
               Actual : constant Dimensionless := Limit_For (Dimensionless'Scaling (Fraction, Exponent));
            begin
               T.Assert
                 (abs (Actual - Reference) <= 1.0E-12,
                  "Derivative scale is independent of coefficient representation" & Exponent'Image);
            end;
         end loop;
      end loop;
   end Test_Mixed_Derivative_Normalization;

   procedure Test_Delta_V_Profile_Region_Boundary (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      --  Am = Jm * (Jm / Sm + Sm / Cm), but the Region 1 jerk plateau Am / Jm - Jm / Sm - Sm / Cm rounds to
      --  -2**(-59). Region 2 must be selected instead. Its profile coincides with Region 1's on this boundary.
      Check_Profile_For_Delta_V
        (200.0 * mm / s,
         3000.0 * mm / s**2,
         1.0E5 * mm / s**3,
         5.0E6 * mm / s**4,
         5.0E8 * mm / s**5,
         Region_2,
         4,
         "Region 1 boundary velocity ramp",
         T);
   end Test_Delta_V_Profile_Region_Boundary;

   procedure Test_Distance_Profile_Region_Boundary (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      Check_Profile_For_Distance
        (0.0 * mm / s,
         100.0 * mm,
         3000.0 * mm / s**2,
         1.0E5 * mm / s**3,
         5.0E6 * mm / s**4,
         5.0E8 * mm / s**5,
         Region_2,
         4,
         "Region 1 boundary distance ramp",
         T);
   end Test_Distance_Profile_Region_Boundary;

   procedure Test_Full_Profile_Region_Boundary (T : in out Trendy_Test.Operation'Class) is
      Am      : constant Acceleration := 3000.0 * mm / s**2;
      Jm      : constant Jerk := 1.0E5 * mm / s**3;
      Sm      : constant Snap := 5.0E6 * mm / s**4;
      Cm      : constant Crackle := 5.0E8 * mm / s**5;
      type Acceleration_Array is array (Positive range <>) of Acceleration;
      type Velocity_Array is array (Positive range <>) of Velocity;
      type Length_Array is array (Positive range <>) of Length;
      Profile : Feedrate_Profile;
   begin
      T.Register;
      Profile := Optimal_Full_Profile (0.0 * mm / s, 200.0 * mm / s, 0.0 * mm / s, 100.0 * mm, Am, Jm, Sm, Cm);
      T.Assert
        (Profile.Accel (3) = 0.0 * s and then Profile.Decel (3) = 0.0 * s,
         "The collapsed jerk plateau has exactly zero duration");
      T.Assert
        (abs (Total_Time (Profile) - (0.5 + 200.0 / 3000.0 + 0.06) * s) < 1.0E-12 * s,
         "The boundary profile retains its optimal duration");
      declare
         Bad_Profile : Feedrate_Profile := Profile;
      begin
         Bad_Profile.Coast := @ + 1.0E-4 * s;
         T.Assert
           (not Profile_Is_Valid (Bad_Profile, 100.0 * mm, 0.0 * mm / s, 0.0 * mm / s, Cm),
            "Nonnegative times must not bypass the final distance check");
      end;
      Profile.Accel (3) := -2.0**(-59) * s;
      T.Assert
        (not Profile_Is_Valid (Profile, 100.0 * mm, 0.0 * mm / s, 0.0 * mm / s, Cm),
         "Validation must still reject even a tiny negative phase time");
      for Accel of
        Acceleration_Array'
          [Acceleration'Adjacent (Am, 0.0 * mm / s**2), Am, Acceleration'Adjacent (Am, 6000.0 * mm / s**2)]
      loop
         for Peak of
           Velocity_Array'
             [Velocity'Adjacent (180.0 * mm / s, 0.0 * mm / s),
              180.0 * mm / s,
              Velocity'Adjacent (180.0 * mm / s, 200.0 * mm / s),
              200.0 * mm / s]
         loop
            for Distance of Length_Array'[10.0 * mm, 40.0 * mm, 100.0 * mm] loop
               Check_Full_Profile
                 (0.0 * mm / s, Peak, 0.0 * mm / s, Distance, Accel, Jm, Sm, Cm, "Region 1 boundary full profile", T);
            end loop;
         end loop;
      end loop;
      Check_Full_Profile
        (30.0 * mm / s,
         230.0 * mm / s,
         10.0 * mm / s,
         100.0 * mm,
         Am,
         Jm,
         Sm,
         Cm,
         "Region 1 boundary with asymmetric nonzero endpoint velocities",
         T);
   end Test_Full_Profile_Region_Boundary;

   procedure Test_Fractional_Power_Profile_Boundary (T : in out Trendy_Test.Operation'Class) is
      Am       : constant Acceleration := 300.0 * mm / s**2;
      Jm       : constant Jerk := 1.0E5 * mm / s**3;
      Cm       : constant Crackle := 5.0E8 * mm / s**5;
      Boundary : constant Velocity := 8.0 * Cm * (0.5 * Am / Cm)**(4.0 / 3.0);
      type Snaps is array (Positive range <>) of Snap;
      type Velocities is array (Positive range <>) of Velocity;
      type Lengths is array (Positive range <>) of Length;
   begin
      T.Register;
      --  Regions 3 and 5 independently evaluate powers 1/3 and 4/3. Exercise their rounded case boundary using
      --  the compiler's native precision, checking the executed endpoint as well as the nonnegative phase times.
      for Sm of Snaps'[5.0E6 * mm / s**4, 1.0E7 * mm / s**4] loop
         for Peak of
           Velocities'
             [Velocity'Adjacent (Boundary, 0.0 * mm / s), Boundary, Velocity'Adjacent (Boundary, Velocity'Last)]
         loop
            for Distance of Lengths'[0.01 * mm, 1.0 * mm, 100.0 * mm] loop
               Check_Full_Profile
                 (0.0 * mm / s,
                  Peak,
                  0.0 * mm / s,
                  Distance,
                  Am,
                  Jm,
                  Sm,
                  Cm,
                  "Fractional-power boundary full profile",
                  T);
            end loop;
         end loop;
      end loop;
   end Test_Fractional_Power_Profile_Boundary;

   procedure Test_Profile_Degenerate_Limits (T : in out Trendy_Test.Operation'Class) is
      Limits  : Scalar_Derivative_Limits;
      Profile : Feedrate_Profile;
      Times   : Feedrate_Profile_Times;
   begin
      T.Register;
      for Zero_Limit in 1 .. 4 loop
         Limits := (100.0 * mm / s**2, 1000.0 * mm / s**3, 10000.0 * mm / s**4, 100000.0 * mm / s**5);
         case Zero_Limit is
            when 1      =>
               Limits.Acceleration_Max := 0.0 * mm / s**2;

            when 2      =>
               Limits.Jerk_Max := 0.0 * mm / s**3;

            when 3      =>
               Limits.Snap_Max := 0.0 * mm / s**4;

            when 4      =>
               Limits.Crackle_Max := 0.0 * mm / s**5;

            when others =>
               null;
         end case;
         begin
            Profile :=
              Optimal_Full_Profile
                (0.0 * mm / s,
                 30.0 * mm / s,
                 0.0 * mm / s,
                 10.0 * mm,
                 Limits.Acceleration_Max,
                 Limits.Jerk_Max,
                 Limits.Snap_Max,
                 Limits.Crackle_Max);
            T.Fail ("Motion from rest requires every derivative limit to be positive");
         exception
            when Constraint_Error =>
               null;
         end;
         begin
            Times :=
              Optimal_Profile_For_Delta_V
                (1.0 * mm / s, Limits.Acceleration_Max, Limits.Jerk_Max, Limits.Snap_Max, Limits.Crackle_Max);
            T.Fail ("A nonzero velocity change cannot use a zero derivative limit");
         exception
            when Constraint_Error =>
               null;
         end;
         Times :=
           Optimal_Profile_For_Delta_V
             (0.0 * mm / s, Limits.Acceleration_Max, Limits.Jerk_Max, Limits.Snap_Max, Limits.Crackle_Max);
         T.Assert (Total_Time (Times) = 0.0 * s, "No ramp is needed for zero velocity change");
         Profile :=
           Optimal_Full_Profile
             (2.0 * mm / s,
              30.0 * mm / s,
              2.0 * mm / s,
              10.0 * mm,
              Limits.Acceleration_Max,
              Limits.Jerk_Max,
              Limits.Snap_Max,
              Limits.Crackle_Max);
         T.Assert
           (Profile.Coast = 5.0 * s and then Total_Time (Profile) = 5.0 * s,
            "Zero derivative limits preserve feasible constant-speed motion");
      end loop;
      Profile := (Accel => [others => 0.0 * s], Coast => 0.0 * s, Decel => [others => 0.0 * s]);
      T.Assert
        (not Profile_Is_Valid (Profile, 1.0 * mm, 0.0 * mm / s, 0.0 * mm / s, 1.0 * mm / s**5),
         "An empty profile cannot cover nonzero distance");
      Profile.Coast := 1.0 * s;
      T.Assert
        (not Profile_Is_Valid (Profile, 1.0 * mm, 1.0 * mm / s, 2.0 * mm / s, 1.0 * mm / s**5),
         "A profile must reach the requested final velocity");
      Profile.Accel := [others => Time'Last];
      T.Assert
        (not Profile_Is_Valid (Profile, 1.0 * mm, 0.0 * mm / s, 0.0 * mm / s, 1.0 * mm / s**5),
         "Overflow while validating a profile is rejected");
      begin
         Times :=
           Optimal_Profile_For_Distance
             (1.0E300 * mm / s, 1.0E-300 * mm, 0.0 * mm / s**2, 0.0 * mm / s**3, 0.0 * mm / s**4, 0.0 * mm / s**5);
         T.Fail ("A positive distance must not underflow to zero motion time");
      exception
         when Constraint_Error =>
            null;
      end;
   end Test_Profile_Degenerate_Limits;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Distance_At_Time_Phases'Access,
         Test_Distance_At_Time_Is_Monotone'Access,
         Test_Profile_Degenerate_Limits'Access,
         Test_Mixed_Derivative_Straight_Line'Access,
         Test_Mixed_Derivative_Time_Scale'Access,
         Test_Mixed_Derivative_Time_Scale_Exponent_Range'Access,
         Test_Mixed_Derivative_Dimensionless_Path'Access,
         Test_Mixed_Derivative_Plain_Limits'Access,
         Test_Mixed_Derivative_Normalization'Access,
         Test_Constant_Speed_Axial_Ceiling'Access,
         Test_Constant_Speed_Axial_Ceiling_Extreme_Ratios'Access,
         Test_Linear_Ratio_Normalization'Access,
         Test_Product_Ratio_Extreme_Factors'Access,
         Test_Mixed_Derivative_Does_Not_Floor_Residual'Access,
         Test_Mixed_Derivative_Stable_Snap_Quadratic'Access,
         Test_Mixed_Derivative_Stable_Crackle_Quadratic'Access,
         Test_Mixed_Derivative_Quadratic_Exponent_Range'Access,
         Test_Mixed_Derivative_Scaled_Powers'Access,
         Test_Mixed_Derivative_Curved_Window_Reduces_Limits'Access,
         Test_Fast_Vs_Slow'Access,
         Test_Integration_Acceleration_To_Velocity'Access,
         Test_Integration_Crackle_To_Snap'Access,
         Test_Integration_Jerk_To_Acceleration'Access,
         Test_Integration_Snap_To_Jerk'Access,
         Test_Integration_Velocity_To_Distance'Access,
         Test_Optimal_Full_Profile_Constraint_Errors'Access,
         Test_Optimal_Full_Profile_Errors'Access,
         Test_Optimal_Full_Profile_Impossible'Access,
         Test_Try_Optimal_Full_Profile'Access,
         Test_Full_Profile_Whose_Ramps_Fill_Distance'Access,
         Test_Regular_Full_Profile_Requests'Access,
         Test_Optimal_Full_Profile_Reach_Max_Vel'Access,
         Test_Optimal_Full_Profile_Start_End_Constraints'Access,
         Test_Optimal_Full_Profile_Triangle'Access,
         Test_Optimal_Full_Profile_Short_Triangle_Distance_Closure'Access,
         Test_Delta_V_Profile_Region_Boundary'Access,
         Test_Distance_Profile_Region_Boundary'Access,
         Test_Full_Profile_Region_Boundary'Access,
         Test_Fractional_Power_Profile_Boundary'Access,
         Test_Workspace_Bounds'Access,
         Test_Helix_Radius_Range'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V1_1'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V1_2'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V1_3'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V1_4'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V2_1'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V2_2'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V2_4'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V3_1'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V3_4'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V4_1'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V4_3'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V4_4'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V5_1'Access,
         Test_Optimal_Profile_For_Delta_V_Case_V5_4'Access,
         Test_Optimal_Profile_For_Distance_Case_D1_1'Access,
         Test_Optimal_Profile_For_Distance_Case_D1_2'Access,
         Test_Optimal_Profile_For_Distance_Case_D1_3'Access,
         Test_Optimal_Profile_For_Distance_Case_D1_4'Access,
         Test_Optimal_Profile_For_Distance_Case_D2_1'Access,
         Test_Optimal_Profile_For_Distance_Case_D2_2'Access,
         Test_Optimal_Profile_For_Distance_Case_D2_4'Access,
         Test_Optimal_Profile_For_Distance_Case_D3_1'Access,
         Test_Optimal_Profile_For_Distance_Case_D3_4'Access,
         Test_Optimal_Profile_For_Distance_Case_D4_1'Access,
         Test_Optimal_Profile_For_Distance_Case_D4_3'Access,
         Test_Optimal_Profile_For_Distance_Case_D4_4'Access,
         Test_Optimal_Profile_For_Distance_Case_D5_1'Access,
         Test_Optimal_Profile_For_Distance_Case_D5_4'Access];
   end All_Tests;

end Prunt.Motion_Planner.Test;
