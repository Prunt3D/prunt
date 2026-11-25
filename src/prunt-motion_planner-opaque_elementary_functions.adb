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

package body Prunt.Motion_Planner.Opaque_Elementary_Functions
  with SPARK_Mode => Off
is

   package Library is new Ada.Numerics.Generic_Elementary_Functions (Float_Type);

   function Sin (X : Float_Type'Base) return Float_Type'Base
   is (Library.Sin (X));

   function Cos (X : Float_Type'Base) return Float_Type'Base
   is (Library.Cos (X));

   function Exp (X : Float_Type'Base) return Float_Type'Base
   is (Library.Exp (X));

   function Log (X : Float_Type'Base) return Float_Type'Base
   is (Library.Log (X));

   function Arctan (Y : Float_Type'Base; X : Float_Type'Base := 1.0) return Float_Type'Base
   is (Library.Arctan (Y, X));

   function "**" (Left, Right : Float_Type'Base) return Float_Type'Base
   is (Library."**" (Left, Right));

end Prunt.Motion_Planner.Opaque_Elementary_Functions;
