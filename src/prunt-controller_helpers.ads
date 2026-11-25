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
--
--  It also holds Initialize_Modules, which resolves module dependencies, so that the tests can run it on their own
--  modules.

pragma Extensions_Allowed (On);

with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Tags;
with Prunt.Config;
with Prunt.Controller_Generic_Types;
with Prunt.Gcode_Arguments;
with Prunt.Indefinite_Ordered_Maps_With_Insertion_Order;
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

   generic
      Modules : Module_Maps.Map;
   procedure Migrate_Module_Config
     (Module_Name : Virtual_String; Old_Version : Config.Config_Schema_Version; Data : in out Config.Config_Data);
   --  Call Migrate_Config of the module in Modules named Module_Name. An instance is the Migrate of Config.Create.

   package Module_Instance_Maps is new
     Prunt.Indefinite_Ordered_Maps_With_Insertion_Order
       (Virtual_String,
        My_Modules.Module_Instance_Shared_Pointers.Ref,
        "=" => My_Modules.Module_Instance_Shared_Pointers."=");
   --  We need the insertion order here so we an start instances in the same order that they are initialised. This
   --  allows for all of an instances dependencies to start before it.

   generic
      with
        function Initialize_Module
          (Module_Name        : Virtual_String;
           Module             : My_Modules.Module'Class;
           Get_Other_Instance :
             access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
           return My_Modules.Module_Instance'Class;
      --  Return Module.Initialize called with Module_Name's configuration and status emitter and Get_Other_Instance.
      with procedure Log (Message : Virtual_String);
   function Initialize_Modules
     (Modules : Module_Maps.Map; Log_Dependency_Tree : Boolean) return Module_Instance_Maps.Map;
   --  Initialize every module in Modules and return the instances in the order their initialization finished, so that
   --  each instance follows those of the modules it requested. A Get_Other_Instance request initializes only the
   --  module whose Instance_Tag it names, so the order of Modules decides only the order of modules that are not
   --  requested.
   --
   --  Raises Program_Error, after logging the request and the initialization chain, when a request names no module in
   --  Modules or names a module that is still initializing, which is a dependency loop. Also raises Program_Error when
   --  two modules have the same Instance_Tag or an instance's tag is not its module's Instance_Tag. Logs the
   --  dependency tree once every module is initialized when Log_Dependency_Tree is True.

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
