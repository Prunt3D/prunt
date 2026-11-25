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

with Prunt.Motion_Planner;

package Prunt.Live_Scale_Slews is

   --  How the step generator changes the speed and the flow of motion as it executes it, after the motion has been
   --  planned, within the limits that the motion was planned for and an overshoot of them.
   --
   --  The step generator executes a planned position P (Tau) at planned time Tau (t) with Tau' = Sigma, the speed
   --  scale, which pausing, resuming and the live feedrate scale all move: a pause, halt or reset takes it to 0.0, and
   --  otherwise it goes to the live feedrate scale. The live flow scale Phi then scales the E motion that this
   --  executes. E is planned at its configured limits, so a flow scale above 1.0 takes E over them in proportion, as
   --  raising the flow asks for. E's limits here are therefore the planned ones times F, the highest flow scale, as if
   --  E had been planned at 1 / F of its limits to leave room for F. While a scale holds still, the executed
   --  derivatives are at most the planned ones, times Phi for E. While it moves, its own derivatives add to them, in
   --  proportion to the planned velocity and the planned derivatives below the one that they add to: for example the
   --  executed acceleration is Sigma**2 * P'' + Sigma' * P'. Each scale therefore moves only as fast as keeps these
   --  terms within the room that is left below the limits, whatever the planned motion does within its limits.
   --
   --  At 100% speed, or at the highest flow scale, the planned motion may use its limits in full, which leaves no room
   --  at all within them, so while a scale moves the executed acceleration, jerk, snap and crackle may exceed the
   --  limits by up to a fraction of them, the overshoot. The executed velocity never exceeds the limits. The room
   --  grows as the scale moves away, so a scale follows a fixed curve, a Cursor from 0.0 to 1.0 along it, whose
   --  derivatives stay in proportion to the room: Sigma = A * Tanh (B * (1 - Cursor)) with A = Sqrt (1 + Overshoot),
   --  whose room 1 + Overshoot - Sigma**2 its derivatives are proportional to, and
   --  Phi = F * (1 + Overshoot) - F * Overshoot * Exp (Lambda * Cursor), whose room F * (1 + Overshoot) - Phi they are
   --  proportional to. The cursor's rate is held at most at a top rate and changes from one rate to another along a
   --  smooth step over a transition time, so the executed derivatives are bounded in terms of these two times alone,
   --  which Timing chooses for the limits. Both scales can move E at once, so they share its overshoot: the speed
   --  scale's timing uses half of it, and the flow scale's the other half. A smaller overshoot makes them slower:
   --  pausing from full speed takes about 4.6 times as long as the slowest axis takes to reach its top speed at its
   --  acceleration limit with 0.001, 3.4 times with 0.01 and 2.2 times with 0.1, and about twice that for E, and a
   --  change of the flow scale over its whole range about 14, 9.4 and 4.7 times as long as E takes.

   Minimum_Overshoot : constant := 0.001;
   Maximum_Overshoot : constant := 0.1;
   --  The range of overshoots, as fractions of the limits, that the scales can be given.

   Default_Overshoot : constant := 0.01;

   function Default_Slew_Overshoot return Dimensionless
   is (Default_Overshoot);
   --  The overshoot of motion executed without a configured one.

   function No_Flow_Headroom return Dimensionless
   is (1.0);
   --  The highest flow scale of motion that no live flow scale above 1.0 applies to.

   type Slew_Limits is private;
   --  The limits of a run of planned motion that the scales move within.

   function Planned_Slew_Limits
     (Params : Motion_Planner.Kinematic_Parameters; Maximum_Flow_Scale, Overshoot : Dimensionless) return Slew_Limits
   with Pre => Maximum_Flow_Scale >= 1.0 and then Overshoot in Minimum_Overshoot .. Maximum_Overshoot;
   --  Return the limits for motion that the planner planned with Params, for scales that may overshoot them by
   --  Overshoot and a flow scale of up to Maximum_Flow_Scale, with E's limits Maximum_Flow_Scale times those of
   --  Params, see the top of this package. Every block of a run has the same parameters.

   type Scale_Kind is (Speed_Scale, Flow_Scale);

   type Slew_Timing is private;
   --  How fast a scale's cursor may move, its top rate and the time that a change of its rate takes, and the curve
   --  that it moves along.

   function Timing (Limits : Slew_Limits; Kind : Scale_Kind) return Slew_Timing;
   --  Return the fastest timing found for the Kind of scale that keeps the executed acceleration, jerk, snap and
   --  crackle within 1 + Overshoot times the limits, and the executed velocity within them, on every axis and
   --  along the path for the speed scale and on E for the flow scale, whatever the other scale does. A pause during
   --  which the speed scale moves is held to these limits like any other movement of it.

   function Full_Slew_Time (Timing : Slew_Timing) return Time;
   --  Return how long the cursor takes from rest at one end of its curve to rest at the other: a pause from full
   --  speed, or a flow change between the highest flow scale and 0.

   function Transition_Time (Timing : Slew_Timing) return Time;
   --  Return how long a change of the cursor's rate takes. A new target that comes during one waits at most this
   --  long to be taken up.

   type Coordinate_Kind is (Axis_Coordinate, Path_Coordinate);

   type Slew_Coordinate (Kind : Coordinate_Kind := Axis_Coordinate) is record
      case Kind is
         when Axis_Coordinate =>
            Axis : Axis_Name := X_Axis;

         when Path_Coordinate =>
            null;
      end case;
   end record;
   --  An axis, or the distance along the path that the tangential limits apply to.

   type Limit_Order is (Acceleration_Order, Jerk_Order, Snap_Order, Crackle_Order);

   type Slew_Cause is record
      Coordinate : Slew_Coordinate;
      Order      : Limit_Order := Acceleration_Order;
   end record;
   --  The limit of a coordinate that the time a scale takes to move is most owed to.

   function Slowest_Limit (Limits : Slew_Limits; Kind : Scale_Kind) return Slew_Cause;
   --  Return the coordinate and the limit of it whose bound on the executed derivative alone needs the longest
   --  Full_Slew_Time for the Kind of scale, of E for the flow scale. Raising that limit, or lowering the limits below
   --  it, shortens the time.

   type Scale_Cursor is private;
   --  A scale moving along its curve, one command at a time.

   function At_Rest (Timing : Slew_Timing; Value : Dimensionless) return Scale_Cursor
   with Pre => Value >= 0.0;
   --  Return a cursor of the scale that Timing is for, moving as Timing allows, at rest at Value. A speed scale above
   --  1.0, or a flow scale above the highest flow scale that the limits have room for, is taken as that highest value.

   procedure Advance (Cursor : in out Scale_Cursor; Target : Dimensionless; Step : Time)
   with Pre => Target >= 0.0 and then Step > 0.0 * s;
   --  Move Cursor on by Step, the time from one command to the next, which must be the same at every call, towards
   --  Target, taken as at most the highest value as for At_Rest. A Target other than the one that the cursor is
   --  moving to is taken up at once while the cursor is at rest or moving at a constant rate, and once a change of
   --  its rate has ended otherwise: a cursor moving away from the new target slows to a stop first, and one moving
   --  towards it goes on to stop at it.

   function Value (Cursor : Scale_Cursor) return Dimensionless;
   --  Return the scale for the current command. At rest it is exactly the value that the cursor came to rest at.

   function Is_At_Rest (Cursor : Scale_Cursor) return Boolean;
   --  Return whether the cursor is at rest at the last target that it took up.

private

   E_Speed_Share : constant := 0.5;
   --  The share of E's overshoot that the speed scale's timing uses. The flow scale's timing uses the rest.

   type Derivative_Order is range 1 .. 5;
   --  Velocity, acceleration, jerk, snap and crackle.

   type Derivative_Bounds is array (Derivative_Order) of Dimensionless;
   --  Bounds on the size of a planned coordinate's derivatives, in millimetres and seconds. Each is at most the
   --  matching limit of the planner, and lowered further where the bounds next to it imply a lower one.

   type Axial_Derivative_Bounds is array (Axis_Name) of Derivative_Bounds;

   type Slew_Limits is record
      Axial              : Axial_Derivative_Bounds := [others => [others => 0.0]];
      Tangential         : Derivative_Bounds := [others => 0.0];
      --  Of the distance along the path, measured as the planner measures it for its tangential limits.
      Maximum_Flow_Scale : Dimensionless := 1.0;
      Overshoot          : Dimensionless := Default_Overshoot;
   end record;

   type Scale_Curve is record
      Kind      : Scale_Kind := Speed_Scale;
      Overshoot : Dimensionless := Default_Overshoot;
      Top       : Dimensionless := 1.0;
      --  The scale at cursor 0.0: 1.0 for the speed scale and the highest flow scale for the flow scale.
      Height    : Dimensionless := 1.0;
      --  A for the speed scale, Sqrt (1 + Overshoot), and unused for the flow scale.
      Steepness : Dimensionless := 1.0;
      --  B for the speed scale and Lambda for the flow scale.
   end record;
   --  The curve that a scale moves along, see the top of this package.

   type Slew_Timing is record
      Curve      : Scale_Curve;
      Top_Rate   : Frequency := 1.0 * hertz;
      --  The cursor's highest rate, in curve lengths per second.
      Transition : Time := 0.0 * s;
      --  How long a change of the cursor's rate by up to Top_Rate takes.
   end record;

   type Rate_Segment is record
      Start, Length : Time := 0.0 * s;
      --  When the segment starts, from the start of the plan, and how long it lasts.
      From_Rate     : Frequency := 0.0 * hertz;
      To_Rate       : Frequency := 0.0 * hertz;
      --  The cursor's rate at the segment's start and end. They differ in a transition and are equal in a cruise.
      From_Position : Dimensionless := 0.0;
      --  Where the cursor is at the segment's start.
   end record;

   type Rate_Segment_Array is array (1 .. 4) of Rate_Segment;

   type Scale_Cursor is record
      Timing          : Slew_Timing;
      Segments        : Rate_Segment_Array := [others => <>];
      Segment_Count   : Natural range 0 .. 4 := 0;
      --  The plan that the cursor follows from where it was when it last took up a target to rest at
      --  Target_Position, after which it stays there.
      Commands        : Natural := 0;
      --  How many commands the plan has run for.
      Position        : Dimensionless := 0.0;
      Rate            : Frequency := 0.0 * hertz;
      In_Transition   : Boolean := False;
      --  Where the cursor is for the current command, how fast it is moving, and whether its rate is changing.
      Target_Position : Dimensionless := 0.0;
      Target_Value    : Dimensionless := 1.0;
      Current_Value   : Dimensionless := 1.0;
   end record;

end Prunt.Live_Scale_Slews;
