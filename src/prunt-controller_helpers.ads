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

--  This package just contains a few functions for Prunt.Controller that are required to be called in the
--  specification but are difficult to implement with expression functions, and things that those functions rely
--  on.
--
--  Specifically, these are Build_Gcode_Dispatch_Map and Build_Gcode_JSON, which we want to call in the specification
--  so we can build the G-code dispatch map and generate a string to pass to the web server generic.

pragma Extensions_Allowed (On);

with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Prunt.Controller_Generic_Types;
with Prunt.Gcode_Arguments;
with Prunt.JSON;
with Prunt.Module_Types;

generic
   with package Generic_Types is new Controller_Generic_Types (<>);
package Prunt.Controller_Helpers is

   use Generic_Types;

   type Gcode_Dispatch_Argument_Kinds is
     array (Gcode_Arguments.Arguments_Index) of Module_Types.Gcode_Argument_Allowed_Kinds;

   type Gcode_Dispatch_Entry is record
      Module_Name    : Virtual_String;
      Argument_Kinds : Gcode_Dispatch_Argument_Kinds;
   end record;

   package Gcode_Dispatch_Entry_Vectors is new Ada.Containers.Vectors (Positive, Gcode_Dispatch_Entry);

   function Return_False (Left, Right : Gcode_Dispatch_Entry_Vectors.Vector with Unreferenced) return Boolean
   is (False);
   --  Treat dispatch-entry vectors as unequal for ordered-map operations that accept an equality function.

   package Gcode_Dispatch_Maps is new
     Ada.Containers.Ordered_Maps
       (Key_Type     => Module_Types.Gcode_Command_Identifier,
        Element_Type => Gcode_Dispatch_Entry_Vectors.Vector,
        "<"          => Module_Types."<",
        "="          => Return_False);

   function Build_Gcode_Dispatch_Map (Active_Modules : Module_Maps.Map) return Gcode_Dispatch_Maps.Map;
   --  Builds symbolic dispatch buckets keyed by command identifier and raises if any command signatures overlap.

   function Matches (Dispatch_Entry : Gcode_Dispatch_Entry; Args : Gcode_Arguments.Arguments) return Boolean;
   --  Returns True when the parsed argument kinds match a symbolic dispatch signature.

   function Find_Module_Name
     (Dispatch_Map : Gcode_Dispatch_Maps.Map;
      Identifier   : Module_Types.Gcode_Command_Identifier;
      Args         : Gcode_Arguments.Arguments) return Virtual_String;
   --  Returns the owning module name for a command or an empty string if no entry matches.

   function Build_Gcode_JSON (Active_Modules : Module_Maps.Map) return JSON.JSON_Value;
   --  Build the web-facing JSON description of every G-code command supplied by Active_Modules.

   function Add_Extra_Modules
     (Default_Modules, Reserved_Names, Extra_Modules : Module_Maps.Map) return Module_Maps.Map;
   --  Return Default_Modules followed by Extra_Modules. Raises Constraint_Error naming the first key of Extra_Modules
   --  that is also a key of Default_Modules or Reserved_Names. Only the keys of Reserved_Names are used.

private

   function Identifier_Image (Identifier : Module_Types.Gcode_Command_Identifier) return String;
   --  Return a compact G-code identifier string such as G1 or M104.

   function Are_Kinds_Disjoint (Left, Right : Module_Types.Gcode_Argument_Allowed_Kinds) return Boolean;
   --  Return True when two argument-kind sets have no common allowed kind.

   function Overlaps (Left, Right : Gcode_Dispatch_Entry) return Boolean;
   --  Return True when two dispatch entries can both match the same parsed command arguments.

   function Build_Dispatch_Entry
     (Module_Name : Virtual_String; Command : Module_Types.Gcode_Command) return Gcode_Dispatch_Entry;
   --  Build a symbolic dispatch entry for one module-owned command variant.

end Prunt.Controller_Helpers;
