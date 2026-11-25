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
--  No contract of this unit is executed, whatever the build profile.

--  The elementary functions which the proved code calls, other than the square root, each a call of the C
--  library's routine which the compiler can see nothing of.
--
--  GNATprove models an elementary function as a mathematical function: two calls with equal arguments give equal
--  results. GCC does not keep to that. It evaluates a call whose argument it knows at compile time, correctly
--  rounded, where the C library's routine is not correctly rounded for every argument. On x86-64 Linux the GNAT
--  runtime also lets it vectorize a loop of calls with glibc's vector routines, which differ from the scalar ones in
--  the last place for most arguments. A proof which takes two such calls to agree is then wrong at run time.
--
--  Each function here has the noipa attribute, so GCC can neither inline it, nor specialize it for a known argument,
--  nor assume anything of its result, and every call of it runs the library's scalar routine on its argument. The
--  square root is not here: IEEE 754 requires it to be correctly rounded, so the library, the instruction, a vector
--  instruction and GCC's own evaluation all give the same result. docs/floating_point.md says how the proved code is
--  kept to these functions.

generic
   type Float_Type is digits <>;
package Prunt.Motion_Planner.Opaque_Elementary_Functions with SPARK_Mode => On, Always_Terminates is

   function Sin (X : Float_Type'Base) return Float_Type'Base
   with Global => null, Post => Sin'Result in -1.0 .. 1.0 and then (if X = 0.0 then Sin'Result = 0.0);

   function Cos (X : Float_Type'Base) return Float_Type'Base
   with Global => null, Post => Cos'Result in -1.0 .. 1.0 and then (if X = 0.0 then Cos'Result = 1.0);

   function Exp (X : Float_Type'Base) return Float_Type'Base
   with Global => null, Post => (if X = 0.0 then Exp'Result = 1.0);

   function Log (X : Float_Type'Base) return Float_Type'Base
   with Global => null, Pre => X > 0.0, Post => (if X = 1.0 then Log'Result = 0.0);

   function Arctan (Y : Float_Type'Base; X : Float_Type'Base := 1.0) return Float_Type'Base
   with
     Global => null,
     Pre    => X /= 0.0 or else Y /= 0.0,
     Post   => (if X > 0.0 and then Y = 0.0 then Arctan'Result = 0.0);

   function "**" (Left, Right : Float_Type'Base) return Float_Type'Base
   with
     Global => null,
     Pre    => Left >= 0.0 and then (if Left = 0.0 then Right > 0.0),
     Post   =>
       "**"'Result >= 0.0
       and then (if Right = 0.0 then "**"'Result = 1.0)
       and then (if Right = 1.0 then "**"'Result = Left)
       and then (if Left = 1.0 then "**"'Result = 1.0)
       and then (if Left = 0.0 then "**"'Result = 0.0);

   --  Each is the function of the same name of an instance of Ada.Numerics.Generic_Elementary_Functions, with the
   --  precondition under which that one does not raise Argument_Error and the postcondition which GNATprove's
   --  specification of that package states. The special values in the postconditions are those which the package's
   --  bodies return themselves, before they call the library. The bounds of the sine, the cosine and the power are
   --  taken on trust, as that specification takes them. Prunt.Motion_Planner.Stereographic_Curves.Test checks them.

private
   pragma SPARK_Mode (Off);

   pragma Machine_Attribute (Sin, "noipa");
   pragma Machine_Attribute (Cos, "noipa");
   pragma Machine_Attribute (Exp, "noipa");
   pragma Machine_Attribute (Log, "noipa");
   pragma Machine_Attribute (Arctan, "noipa");
   pragma Machine_Attribute ("**", "noipa");

end Prunt.Motion_Planner.Opaque_Elementary_Functions;
