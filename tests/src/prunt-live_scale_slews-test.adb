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

package body Prunt.Live_Scale_Slews.Test is

   pragma Extensions_Allowed (On);

   type Axis_Limits is record
      Velocity     : Dimensionless;
      Acceleration : Dimensionless;
   end record;
   --  In mm/s and mm/s**2. The jerk, snap and crackle limits are 100, 1E5 and 1E9 times the acceleration limit, the
   --  starting points that the Kinematics module suggests.

   type Kinematic_Parameters_List is array (Positive range <>) of Motion_Planner.Kinematic_Parameters;

   function Configured
     (XY, Z, E : Axis_Limits; XY_Acceleration_Disabled : Boolean := False) return Motion_Planner.Kinematic_Parameters
   is
      function Limits (Axis : Axis_Name) return Axis_Limits
      is (case Axis is
            when X_Axis | Y_Axis => XY,
            when Z_Axis          => Z,
            when E_Axis          => E);
   begin
      return
        (Tangential_Velocity_Max     => 1.0E24 * mm / s,
         Tangential_Acceleration_Max => 1.0E24 * mm / s**2,
         Tangential_Jerk_Max         => 1.0E24 * mm / s**3,
         Tangential_Snap_Max         => 1.0E24 * mm / s**4,
         Tangential_Crackle_Max      => 1.0E24 * mm / s**5,
         Axial_Velocity_Maxes        => [for Axis in Axis_Name => Limits (Axis).Velocity * mm / s],
         Axial_Acceleration_Maxes    =>
           [for Axis in Axis_Name =>
              (if XY_Acceleration_Disabled and then Axis in X_Axis | Y_Axis
               then 1.0E24
               else Limits (Axis).Acceleration)
              * mm
              / s**2],
         Axial_Jerk_Maxes            => [for Axis in Axis_Name => 100.0 * Limits (Axis).Acceleration * mm / s**3],
         Axial_Snap_Maxes            => [for Axis in Axis_Name => 1.0E5 * Limits (Axis).Acceleration * mm / s**4],
         Axial_Crackle_Maxes         => [for Axis in Axis_Name => 1.0E9 * Limits (Axis).Acceleration * mm / s**5],
         others                      => <>);
   end Configured;

   Typical  : constant Motion_Planner.Kinematic_Parameters :=
     Configured ((300.0, 3000.0), (10.0, 100.0), (50.0, 1000.0));
   Slow     : constant Motion_Planner.Kinematic_Parameters :=
     Configured ((300.0, 1000.0), (10.0, 100.0), (25.0, 250.0));
   Weak_E   : constant Motion_Planner.Kinematic_Parameters :=
     Configured ((300.0, 3000.0), (10.0, 100.0), (13.0, 10.0));
   --  The extruder of the review that this was found in, which took 1.3 s to reach its top speed.
   Jerk_Led : constant Motion_Planner.Kinematic_Parameters :=
     Configured ((300.0, 3000.0), (10.0, 100.0), (50.0, 1000.0), XY_Acceleration_Disabled => True);
   --  X and Y with the acceleration limit disabled and only the jerk limit, of 3E5 mm/s**3, bounding it.
   Tight    : constant Motion_Planner.Kinematic_Parameters :=
     (Typical
      with delta
        Axial_Jerk_Maxes    => [others => 3.0E4 * mm / s**3],
        Axial_Snap_Maxes    => [others => 3.0E6 * mm / s**4],
        Axial_Crackle_Maxes => [others => 3.0E8 * mm / s**5]);
   --  Jerk, snap and crackle limits low enough to matter as much as the acceleration limits.

   function Full_Time
     (Params    : Motion_Planner.Kinematic_Parameters;
      Flow      : Dimensionless;
      Kind      : Scale_Kind;
      Overshoot : Dimensionless := Default_Overshoot) return Time
   is (Full_Slew_Time (Timing (Planned_Slew_Limits (Params, Flow, Overshoot), Kind)));

   procedure Test_Flow_Room_Leaves_Timing (T : in out Trendy_Test.Operation'Class) is
      --  E is planned at its configured limits, which a flow scale above 1.0 takes it over, and the scales move as
      --  they would for E planned at 1 / 1.3 of them to leave room for 130 %. Weak_E's E is what makes its pause slow.
      function Divided (Params : Motion_Planner.Kinematic_Parameters) return Motion_Planner.Kinematic_Parameters;
      --  Return Params with E's limits divided by 1.3.

      function Divided (Params : Motion_Planner.Kinematic_Parameters) return Motion_Planner.Kinematic_Parameters is
         Result : Motion_Planner.Kinematic_Parameters := Params;
      begin
         Result.Axial_Velocity_Maxes (E_Axis) := @ / 1.3;
         Result.Axial_Acceleration_Maxes (E_Axis) := @ / 1.3;
         Result.Axial_Jerk_Maxes (E_Axis) := @ / 1.3;
         Result.Axial_Snap_Maxes (E_Axis) := @ / 1.3;
         Result.Axial_Crackle_Maxes (E_Axis) := @ / 1.3;
         return Result;
      end Divided;

      function Close (Value, Expected : Time) return Boolean
      is (abs (Value - Expected) <= 1.0E-6 * abs Expected);
   begin
      T.Register;

      for Params of Kinematic_Parameters_List'(Typical, Weak_E) loop
         for Kind in Scale_Kind loop
            T.Assert
              (Close (Full_Time (Params, 1.3, Kind), Full_Time (Divided (Params), 1.3, Kind)),
               Kind'Image
               & ": E planned at its configured limits moves as if planned with room for the flow; took"
               & Dimensionless'Image (Full_Time (Params, 1.3, Kind) / s)
               & " s, and"
               & Dimensionless'Image (Full_Time (Divided (Params), 1.3, Kind) / s)
               & " s with room");
         end loop;
      end loop;
   end Test_Flow_Room_Leaves_Timing;

   procedure Test_Full_Slew_Times (T : in out Trendy_Test.Operation'Class) is
      --  Each axis below takes at most 0.1 s to reach its top speed at its acceleration limit, but Slow's X and Y take
      --  0.3 s and Weak_E's E takes 1.3 s. A pause cannot take less than Log (4 / Overshoot) / 2, about 3.0 for the
      --  default 0.01, times the longest, nor a flow change over its whole range less than
      --  Log ((1 + Overshoot) / Overshoot), about 4.6, times E's, and E's half share of the room roughly doubles both
      --  for E.
      Typical_Pause  : constant Time := Full_Time (Typical, 1.3, Speed_Scale);
      Slow_Pause     : constant Time := Full_Time (Slow, 1.3, Speed_Scale);
      Typical_Flow   : constant Time := Full_Time (Typical, 1.3, Flow_Scale);
      Weak_E_Flow    : constant Time := Full_Time (Weak_E, 1.3, Flow_Scale);
      Jerk_Led_Pause : constant Time := Full_Time (Jerk_Led, 1.0, Speed_Scale);
      Least_Room     : constant Time := Full_Time (Slow, 1.3, Speed_Scale, Minimum_Overshoot);
      Most_Room      : constant Time := Full_Time (Slow, 1.3, Speed_Scale, Maximum_Overshoot);

      function Image (Value : Time) return String
      is (Dimensionless'Image (Value / s) & " s");
   begin
      T.Register;

      T.Assert
        (Typical_Pause > 0.3 * s and then Typical_Pause < 0.45 * s,
         "A typical machine pauses from full speed in under half a second; took" & Image (Typical_Pause));
      T.Assert
        (Slow_Pause > 0.9 * s and then Slow_Pause < 1.0 * s,
         "A machine three times as slow to reach its top speed pauses about three times as slowly; took"
         & Image (Slow_Pause));
      --  Typical's E takes 0.05 s to reach its top speed.
      T.Assert
        (Typical_Flow > 0.45 * s and then Typical_Flow < 0.55 * s,
         "A typical extruder changes its flow over the whole range in about half a second; took"
         & Image (Typical_Flow));
      T.Assert
        (Weak_E_Flow > 11.5 * s and then Weak_E_Flow < 13.0 * s,
         "The review's extruder needs about twelve seconds; took" & Image (Weak_E_Flow));
      T.Assert
        (Jerk_Led_Pause > 0.0 * s and then Jerk_Led_Pause < 1.0 * s,
         "A disabled acceleration limit is bounded by the velocity and jerk limits next to it; took"
         & Image (Jerk_Led_Pause));
      T.Assert
        (Least_Room > 1.2 * s and then Least_Room < 1.35 * s and then Most_Room > 0.5 * s and then Most_Room < 0.6 * s,
         "More overshoot pauses faster; took" & Image (Least_Room) & " with the least and" & Image (Most_Room)
         & " with the most");
   end Test_Full_Slew_Times;

   procedure Test_Slowest_Limit (T : in out Trendy_Test.Operation'Class) is
      Limits      : constant Slew_Limits :=
        Planned_Slew_Limits (Slow, 1.3, Default_Overshoot);
      Z_Slow      : constant Slew_Limits :=
        Planned_Slew_Limits
          ((Typical
            with delta Axial_Acceleration_Maxes => [Z_Axis => 20.0 * mm / s**2, others => 3000.0 * mm / s**2]),
           1.3,
           Default_Overshoot);
      Low_Crackle : constant Slew_Limits :=
        Planned_Slew_Limits
          ((Typical
            with delta
              Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
              Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
              Axial_Jerk_Maxes         => [others => 1_000.0 * mm / s**3],
              Axial_Snap_Maxes         => [others => 1.0E4 * mm / s**4],
              Axial_Crackle_Maxes      => [X_Axis => 1.0E4 * mm / s**5, others => 1.0E5 * mm / s**5]),
           1.0,
           Default_Overshoot);
      --  Every derivative limit takes 0.1 s to reach the one below it, except X's crackle limit, which takes 1 s to
      --  reach its snap limit.
      Slowest     : constant Slew_Cause := Slowest_Limit (Limits, Speed_Scale);
   begin
      T.Register;

      T.Assert
        (Slowest.Coordinate.Kind = Axis_Coordinate
         and then Slowest.Coordinate.Axis in X_Axis | Y_Axis
         and then Slowest.Order = Acceleration_Order,
         "The acceleration limits of the axes slowest to reach their top speed make the pause slow");
      T.Assert
        (Slowest_Limit (Z_Slow, Speed_Scale)
         = (Coordinate => (Kind => Axis_Coordinate, Axis => Z_Axis), Order => Acceleration_Order),
         "A Z axis that takes 0.5 s to reach its top speed makes the pause slow");
      T.Assert
        (Slowest_Limit (Low_Crackle, Speed_Scale)
         = (Coordinate => (Kind => Axis_Coordinate, Axis => X_Axis), Order => Crackle_Order),
         "A crackle limit far below the snap limit makes the pause slow");
      T.Assert
        (Slowest_Limit (Limits, Flow_Scale).Coordinate = (Kind => Axis_Coordinate, Axis => E_Axis),
         "Only E limits the flow scale");
   end Test_Slowest_Limit;

   --  Moving cursors.

   type Target_Change is record
      At_Fraction : Dimensionless;
      --  When the target changes, as a fraction of the time that the cursor takes over its whole curve.
      Target      : Dimensionless;
   end record;

   type Target_Changes is array (Positive range <>) of Target_Change;

   Samples_Per_Full_Slew : constant := 20_000;

   procedure Check_Cursor
     (T         : in out Trendy_Test.Operation'Class;
      Name      : String;
      Params    : Motion_Planner.Kinematic_Parameters;
      Flow      : Dimensionless;
      Overshoot : Dimensionless;
      Kind      : Scale_Kind;
      Start     : Dimensionless;
      Changes   : Target_Changes;
      Final     : Dimensionless)
   is
      --  Move a cursor from rest at Start through Changes and check that it ends at rest at Final, and that at every
      --  command the scale's derivatives, taken from central differences of its values, keep the executed motion's
      --  worst case within its share of the overshoot, with 1% of the share for the differences.
      Limits  : constant Slew_Limits := Planned_Slew_Limits (Params, Flow, Overshoot);
      Timings : constant Slew_Timing := Timing (Limits, Kind);
      Full    : constant Time := Full_Slew_Time (Timings);
      Step    : constant Time := Full / Dimensionless (Samples_Per_Full_Slew);
      H       : constant Dimensionless := Step / s;
      Cursor  : Scale_Cursor := At_Rest (Timings, Start);
      History : array (0 .. 4) of Dimensionless := [others => Start];
      --  The scale for the last five commands, the latest last.
      Target  : Dimensionless := Start;
      Next    : Positive := Changes'First;
      Worst   : Dimensionless := 0.0;
      Total   : constant Natural := (2 + Natural (Changes'Length)) * Samples_Per_Full_Slew;

      function Executed_Worst return Dimensionless;
      --  How far the worst case at History (2) is over the planned bounds, as a fraction of the share of the overshoot
      --  that the Kind of scale may use, for every coordinate that it moves.

      function Executed_Worst return Dimensionless is
         V      : constant Dimensionless := History (2);
         D1     : constant Dimensionless := abs (History (3) - History (1)) / (2.0 * H);
         D2     : constant Dimensionless := abs (History (3) - 2.0 * History (2) + History (1)) / H**2;
         D3     : constant Dimensionless :=
           abs (History (4) - 2.0 * History (3) + 2.0 * History (1) - History (0)) / (2.0 * H**3);
         D4     : constant Dimensionless :=
           abs (History (4) - 4.0 * History (3) + 6.0 * History (2) - 4.0 * History (1) + History (0)) / H**4;
         Result : Dimensionless := 0.0;
      begin
         case Kind is
            when Speed_Scale =>
               for Coordinate in 1 .. 5 loop
                  declare
                     P      : constant Derivative_Bounds :=
                       (case Coordinate is
                          when 1      => Limits.Axial (X_Axis),
                          when 2      => Limits.Axial (Y_Axis),
                          when 3      => Limits.Axial (Z_Axis),
                          when 4      => Limits.Axial (E_Axis),
                          when others => Limits.Tangential);
                     Share  : constant Dimensionless := (if Coordinate = 4 then E_Speed_Share else 1.0);
                     Totals : constant array (Derivative_Order range 2 .. 5) of Dimensionless :=
                       [2 => P (2) * V**2 + P (1) * D1,
                        3 => P (3) * V**3 + P (2) * 3.0 * V * D1 + P (1) * D2,
                        4 =>
                          P (4) * V**4 + P (3) * 6.0 * V**2 * D1 + P (2) * (4.0 * V * D2 + 3.0 * D1**2) + P (1) * D3,
                        5 =>
                          P (5) * V**5 + P (4) * 10.0 * V**3 * D1 + P (3) * (10.0 * V**2 * D2 + 15.0 * V * D1**2)
                          + P (2) * (5.0 * V * D3 + 10.0 * D1 * D2)
                          + P (1) * D4];
                     --  Faa di Bruno's formula, every planned derivative at its bound with the signs that add up.
                  begin
                     if P (1) > 0.0 then
                        for K in Totals'Range loop
                           Result := Dimensionless'Max (Result, (Totals (K) / P (K) - 1.0) / (Share * Overshoot));
                        end loop;
                     end if;
                  end;
               end loop;

            when Flow_Scale  =>
               declare
                  P      : constant Derivative_Bounds := Limits.Axial (E_Axis);
                  Y      : constant Derivative_Bounds :=
                    [for Order in Derivative_Order =>
                       (if Order = 1 then P (Order) else (1.0 + Overshoot) * P (Order))];
                  --  Bounds on the lower derivatives of the E motion that the speed scale executes.
                  Top    : constant Derivative_Bounds :=
                    [for Order in Derivative_Order => (1.0 + E_Speed_Share * Overshoot) * P (Order)];
                  --  The most that the speed scale's share of the room lets its own derivative reach.
                  Totals : constant array (Derivative_Order range 2 .. 5) of Dimensionless :=
                    [2 => V * Top (2) + D1 * Y (1),
                     3 => V * Top (3) + 2.0 * D1 * Y (2) + D2 * Y (1),
                     4 => V * Top (4) + 3.0 * D1 * Y (3) + 3.0 * D2 * Y (2) + D3 * Y (1),
                     5 => V * Top (5) + 4.0 * D1 * Y (4) + 6.0 * D2 * Y (3) + 4.0 * D3 * Y (2) + D4 * Y (1)];
                  --  Leibniz's rule, with the speed scale using its share at the same time.
               begin
                  for K in Totals'Range loop
                     Result := Dimensionless'Max (Result, (Totals (K) / (Flow * P (K)) - 1.0) / Overshoot);
                  end loop;
               end;
         end case;
         return Result;
      end Executed_Worst;
   begin
      for Sample in 1 .. Total loop
         if Next <= Changes'Last
           and then Dimensionless (Sample) >= Changes (Next).At_Fraction * Dimensionless (Samples_Per_Full_Slew)
         then
            Target := Changes (Next).Target;
            Next := Next + 1;
         end if;

         Advance (Cursor, Target, Step);
         History := [History (1), History (2), History (3), History (4), Value (Cursor)];
         if Sample >= 4 then
            Worst := Dimensionless'Max (Worst, Executed_Worst);
         end if;
      end loop;

      T.Assert
        (Worst <= 1.01,
         Name
         & " with an overshoot of"
         & Overshoot'Image
         & ": the executed motion keeps within its share of the overshoot; the worst case uses"
         & Worst'Image
         & " of it");
      T.Assert
        (Is_At_Rest (Cursor) and then Value (Cursor) = Final,
         Name & ": the cursor comes to rest at" & Final'Image & "; it is at" & Value (Cursor)'Image);
   end Check_Cursor;

   procedure Test_Cursors_Keep_To_Limits (T : in out Trendy_Test.Operation'Class) is
      procedure Check_All (Params : Motion_Planner.Kinematic_Parameters; Overshoot : Dimensionless);
      --  Check every scenario for Params and Overshoot.

      procedure Check_All (Params : Motion_Planner.Kinematic_Parameters; Overshoot : Dimensionless) is
      begin
         --  A pause from full speed, and a resume that a second pause turns back down while it cruises.
         Check_Cursor
           (T, "Pause", Params, 1.3, Overshoot, Speed_Scale, 1.0, [(0.0, 0.0), (1.2, 1.0), (1.5, 0.0)], 0.0);
         --  A resume that a pause turns back down while it is still speeding up, so it finishes that first.
         Check_Cursor (T, "Early turn", Params, 1.3, Overshoot, Speed_Scale, 0.0, [(0.0, 1.0), (0.02, 0.0)], 0.0);
         --  Live feedrate changes in quick succession, one reversing the last, and one just after another.
         Check_Cursor
           (T,
            "Feedrate changes",
            Params,
            1.3,
            Overshoot,
            Speed_Scale,
            1.0,
            [(0.0, 0.5), (0.2, 0.8), (0.4, 0.3), (0.41, 0.9), (1.5, 0.95), (1.51, 0.2)],
            0.2);
         --  Flow changes over the whole range, a reversal and a small change.
         Check_Cursor
           (T,
            "Flow changes",
            Params,
            1.3,
            Overshoot,
            Flow_Scale,
            1.0,
            [(0.0, 1.3), (0.5, 0.1), (0.8, 1.3), (2.0, 1.25)],
            1.25);
      end Check_All;
   begin
      T.Register;

      for Params of Kinematic_Parameters_List'(Typical, Slow, Jerk_Led, Tight) loop
         Check_All (Params, Default_Overshoot);
      end loop;
      Check_All (Typical, Minimum_Overshoot);
      Check_All (Tight, Maximum_Overshoot);
   end Test_Cursors_Keep_To_Limits;

   procedure Test_Cursor_Holds_Exact_Values (T : in out Trendy_Test.Operation'Class) is
      Limits   : constant Slew_Limits :=
        Planned_Slew_Limits (Typical, 1.3, Default_Overshoot);
      Speed    : Scale_Cursor := At_Rest (Timing (Limits, Speed_Scale), 1.0);
      Flow     : Scale_Cursor := At_Rest (Timing (Limits, Flow_Scale), 1.0);
      Too_High : constant Scale_Cursor := At_Rest (Timing (Limits, Flow_Scale), 1.5);
   begin
      T.Register;

      for Command in 1 .. 1_000 loop
         Advance (Speed, 1.0, 0.001 * s);
         Advance (Flow, 1.0, 0.001 * s);
      end loop;
      T.Assert
        (Value (Speed) = 1.0 and then Value (Flow) = 1.0 and then Is_At_Rest (Speed) and then Is_At_Rest (Flow),
         "A cursor at rest stays exactly at its value, so unscaled motion stays as planned");
      T.Assert (Value (Too_High) = 1.3, "A flow scale above the room planned for is taken as the highest");
   end Test_Cursor_Holds_Exact_Values;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Flow_Room_Leaves_Timing'Access,
         Test_Full_Slew_Times'Access,
         Test_Slowest_Limit'Access,
         Test_Cursors_Keep_To_Limits'Access,
         Test_Cursor_Holds_Exact_Values'Access];
   end All_Tests;

end Prunt.Live_Scale_Slews.Test;
