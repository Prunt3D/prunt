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

with Ada.Strings;
with Ada.Strings.Fixed;
with VSS.Strings.Conversions;

package body Prunt.Controller_Helpers is

   pragma Extensions_Allowed (On);

   function Identifier_Image (Identifier : Module_Types.Gcode_Command_Identifier) return String is
      use Ada.Strings;
      use Ada.Strings.Fixed;
   begin
      --  Using a case here is a bit cleaner than doing 'Pos and 'Val shenanigans to convert the Wide_Wide_Character to
      --  a Character. GNAT will warn us if we add new argument letters to the static predicate without updating this.
      case Identifier.Argument is
         when 'G' =>
            return "G" & Trim (Integer (Identifier.Number)'Image, Both);

         when 'M' =>
            return "M" & Trim (Integer (Identifier.Number)'Image, Both);
      end case;
   end Identifier_Image;

   function Are_Kinds_Disjoint (Left, Right : Module_Types.Gcode_Argument_Allowed_Kinds) return Boolean is
      use Gcode_Arguments;
   begin
      for Kind in Argument_Kind loop
         if Left (Kind) and then Right (Kind) then
            return False;
         end if;
      end loop;

      return True;
   end Are_Kinds_Disjoint;

   function Overlaps (Left, Right : Gcode_Dispatch_Entry) return Boolean is
      use Module_Types;
   begin
      for Index in Gcode_User_Argument_Index loop
         if Are_Kinds_Disjoint (Left.Argument_Kinds (Index), Right.Argument_Kinds (Index)) then
            return False;
         end if;
      end loop;

      return True;
   end Overlaps;

   function Build_Dispatch_Entry
     (Module_Name : Virtual_String; Command : Module_Types.Gcode_Command) return Gcode_Dispatch_Entry
   is
      use Gcode_Arguments;

      Result : Gcode_Dispatch_Argument_Kinds := [others => [Non_Existent_Kind => True, others => False]];
   begin
      for C in Command.Arguments.Iterate loop
         Result (C.Key) := C.Element.Allowed_Kinds;
      end loop;

      return (Module_Name => Module_Name, Argument_Kinds => Result);
   end Build_Dispatch_Entry;

   function Build_Gcode_Dispatch_Map (Active_Modules : Module_Maps.Map) return Gcode_Dispatch_Maps.Map is
      use Gcode_Dispatch_Entry_Vectors;
      use Gcode_Dispatch_Maps;

      Active_Module_Gcode_Dispatch_Map : Gcode_Dispatch_Maps.Map := [];
   begin
      for C in Active_Modules.Iterate loop
         for G of Module_Maps.Element (C).Gcode_Commands loop
            declare
               New_Entry : constant Gcode_Dispatch_Entry := Build_Dispatch_Entry (Module_Maps.Key (C), G);
            begin
               if Active_Module_Gcode_Dispatch_Map.Contains (G.Identifier) then
                  declare
                     Entries : constant Vector := Active_Module_Gcode_Dispatch_Map.Element (G.Identifier);
                  begin
                     for Existing_Entry of Entries loop
                        if Overlaps (Existing_Entry, New_Entry) then
                           raise Program_Error
                             with
                               "G-code command overlap detected for "
                               & Identifier_Image (G.Identifier)
                               & " between modules """
                               & Conversions.To_UTF_8_String (Existing_Entry.Module_Name)
                               & """ and """
                               & Conversions.To_UTF_8_String (New_Entry.Module_Name)
                               & """.";
                        end if;
                     end loop;

                     Active_Module_Gcode_Dispatch_Map.Replace (G.Identifier, Entries & New_Entry);
                  end;
               else
                  Active_Module_Gcode_Dispatch_Map.Insert (G.Identifier, [New_Entry]);
               end if;
            end;
         end loop;
      end loop;

      return Active_Module_Gcode_Dispatch_Map;
   end Build_Gcode_Dispatch_Map;

   function Matches (Dispatch_Entry : Gcode_Dispatch_Entry; Args : Gcode_Arguments.Arguments) return Boolean is
      use Gcode_Arguments;
      use Module_Types;
   begin
      for Index in Gcode_User_Argument_Index loop
         if not Dispatch_Entry.Argument_Kinds (Index) (Kind (Args, Index)) then
            return False;
         end if;
      end loop;

      return True;
   end Matches;

   function Find_Module_Name
     (Dispatch_Map : Gcode_Dispatch_Maps.Map;
      Identifier   : Module_Types.Gcode_Command_Identifier;
      Args         : Gcode_Arguments.Arguments) return Virtual_String
   is
      Result : Virtual_String;
   begin
      if not Dispatch_Map.Contains (Identifier) then
         return "";
      end if;

      for Dispatch_Entry of Dispatch_Map.Element (Identifier) loop
         if Matches (Dispatch_Entry, Args) then
            if Result.Is_Empty then
               Result := Dispatch_Entry.Module_Name;
            else
               raise Program_Error with "Ambiguous G-code dispatch for " & Identifier_Image (Identifier) & ".";
            end if;
         end if;
      end loop;

      return Result;
   end Find_Module_Name;

   function Build_Gcode_JSON (Active_Modules : Module_Maps.Map) return JSON.JSON_Value is
      use Prunt.JSON;
      Root_Object : constant JSON_Value := Create_Object;
   begin
      for C in Active_Modules.Iterate loop
         declare
            Module_Commands : JSON_Array := Empty_Array;
         begin
            for G of Module_Maps.Element (C).Gcode_Commands loop
               declare
                  use Prunt.Gcode_Arguments;

                  Command_Object    : constant JSON_Value := Create_Object;
                  Identifier_Object : constant JSON_Value := Create_Object;
                  Args_Object       : constant JSON_Value := Create_Object;
               begin
                  Identifier_Object.Set_Field ("Argument", To_Virtual_String ("" & G.Identifier.Argument));
                  Identifier_Object.Set_Field ("Number", Integer (G.Identifier.Number));

                  Command_Object.Set_Field ("Identifier", Identifier_Object);
                  Command_Object.Set_Field ("Name", G.Name);
                  Command_Object.Set_Field ("Description", G.Description);

                  for Arg in G.Arguments.Iterate loop
                     declare
                        Arg_Object        : constant JSON_Value := Create_Object;
                        Allowed_Kinds_Arr : JSON_Array := Empty_Array;
                     begin
                        Arg_Object.Set_Field ("Description", Arg.Element.Description);

                        for Kind in Argument_Kind when Arg.Element.Allowed_Kinds (Kind) loop
                           case Kind is
                              when Non_Existent_Kind =>
                                 Allowed_Kinds_Arr.Append (Create ("Non_Existent"));

                              when No_Value_Kind     =>
                                 Allowed_Kinds_Arr.Append (Create ("No_Value"));

                              when Integer_Kind      =>
                                 Allowed_Kinds_Arr.Append (Create ("Integer"));

                              when Float_Kind        =>
                                 Allowed_Kinds_Arr.Append (Create ("Real"));

                              when String_Kind       =>
                                 Allowed_Kinds_Arr.Append (Create ("String"));
                           end case;
                        end loop;
                        Arg_Object.Set_Field ("Allowed_Kinds", Allowed_Kinds_Arr);
                        Args_Object.Set_Field (To_Virtual_String ("" & Arg.Key), Arg_Object);
                     end;
                  end loop;

                  Command_Object.Set_Field ("Arguments", Args_Object);
                  Module_Commands.Append (Command_Object);
               end;
            end loop;

            Root_Object.Set_Field (Module_Maps.Key (C), Module_Commands);
         end;
      end loop;

      return Root_Object;
   end Build_Gcode_JSON;

   function Add_Extra_Modules (Default_Modules, Reserved_Names, Extra_Modules : Module_Maps.Map) return Module_Maps.Map
   is
   begin
      for C in Extra_Modules.Iterate loop
         if Default_Modules.Contains (Module_Maps.Key (C)) or else Reserved_Names.Contains (Module_Maps.Key (C)) then
            raise Constraint_Error
              with
                "Extra module name """
                & Conversions.To_UTF_8_String (Module_Maps.Key (C))
                & """ is reserved for a default module.";
         end if;
      end loop;

      return Module_Maps."&" (Default_Modules, Extra_Modules);
   end Add_Extra_Modules;

   procedure Migrate_Module_Config
     (Module_Name : Virtual_String; Old_Version : Config.Config_Schema_Version; Data : in out Config.Config_Data) is
   begin
      Module_Maps.Element (Modules, Module_Name).Migrate_Config (Old_Version, Data);
   end Migrate_Module_Config;

   function Initialize_Modules
     (Modules : Module_Maps.Map; Log_Dependency_Tree : Boolean) return Module_Instance_Maps.Map
   is
      use Module_Maps;
      use Module_Instance_Maps;
      use type Ada.Tags.Tag;

      type Dependency_Request is record
         Requester     : Virtual_String;
         Requested_Tag : Ada.Tags.Tag;
      end record;

      package Dependency_Request_Vectors is new Ada.Containers.Vectors (Positive, Dependency_Request);
      package String_Vectors is new Ada.Containers.Vectors (Positive, Virtual_String);

      Result               : Module_Instance_Maps.Map := [];
      Initialization_Stack : String_Vectors.Vector := [];
      Dependency_Requests  : Dependency_Request_Vectors.Vector := [];

      function Find_Module (Tag : Ada.Tags.Tag) return Module_Maps.Cursor;
      --  Return the module in Modules whose Instance_Tag is Tag, or No_Element if there is none.

      function Find_Module (Tag : Ada.Tags.Tag) return Module_Maps.Cursor is
      begin
         for C in Modules.Iterate loop
            if Element (C).Instance_Tag = Tag then
               return C;
            end if;
         end loop;

         return Module_Maps.No_Element;
      end Find_Module;

      procedure Record_Dependency_Request (Requester : Virtual_String; Requested_Tag : Ada.Tags.Tag);
      --  Record a dependency request unless the same requester and requested tag have already been recorded.

      procedure Record_Dependency_Request (Requester : Virtual_String; Requested_Tag : Ada.Tags.Tag) is
      begin
         for Request of Dependency_Requests loop
            if Request.Requester = Requester and then Request.Requested_Tag = Requested_Tag then
               return;
            end if;
         end loop;

         Dependency_Requests.Append (Dependency_Request'(Requester => Requester, Requested_Tag => Requested_Tag));
      end Record_Dependency_Request;

      function Direct_Dependencies (Module_Name : Virtual_String) return String_Vectors.Vector;
      --  Return the unique module names directly requested by Module_Name during initialization.

      function Direct_Dependencies (Module_Name : Virtual_String) return String_Vectors.Vector is
         Dependencies : String_Vectors.Vector := [];
         Seen         : Config.Discrete_String_Sets.Set := [];
      begin
         for Request of Dependency_Requests loop
            if Request.Requester = Module_Name then
               declare
                  Dependency_Name : constant Virtual_String := Key (Find_Module (Request.Requested_Tag));
               begin
                  if not Seen.Contains (Dependency_Name) then
                     Dependencies.Append (Dependency_Name);
                     Seen.Insert (Dependency_Name);
                  end if;
               end;
            end if;
         end loop;

         return Dependencies;
      end Direct_Dependencies;

      function Has_Incoming_Dependency (Module_Name : Virtual_String) return Boolean;
      --  Return True when another module directly depends on Module_Name.

      function Has_Incoming_Dependency (Module_Name : Virtual_String) return Boolean is
      begin
         for C in Modules.Iterate loop
            for Dependency_Name of Direct_Dependencies (Key (C)) loop
               if Dependency_Name = Module_Name then
                  return True;
               end if;
            end loop;
         end loop;

         return False;
      end Has_Incoming_Dependency;

      procedure Log_Module_Dependency_Tree;
      --  Log the module dependency tree using the dependency requests recorded during initialization.

      procedure Log_Module_Dependency_Tree is
         Expanded : Config.Discrete_String_Sets.Set := [];
         Path     : Config.Discrete_String_Sets.Set := [];

         procedure Log_Subtree (Module_Name : Virtual_String; Prefix : Virtual_String);

         procedure Log_Subtree (Module_Name : Virtual_String; Prefix : Virtual_String) is
         begin
            if Path.Contains (Module_Name) then
               Log (Prefix & Module_Name & " (cycle)");
               return;
            end if;

            if Expanded.Contains (Module_Name) then
               Log (Prefix & Module_Name & " (already shown)");
               return;
            end if;

            Log (Prefix & Module_Name);
            Expanded.Insert (Module_Name);
            Path.Insert (Module_Name);

            for Dependency_Name of Direct_Dependencies (Module_Name) loop
               Log_Subtree (Dependency_Name, "  " & Prefix);
            end loop;

            Path.Delete (Module_Name);
         end Log_Subtree;
      begin
         Log ("Module dependency tree:");

         for C in Modules.Iterate loop
            if not Has_Incoming_Dependency (Key (C)) then
               Log_Subtree (Key (C), "- ");
            end if;
         end loop;

         for C in Modules.Iterate loop
            if not Expanded.Contains (Key (C)) then
               Log_Subtree (Key (C), "- ");
            end if;
         end loop;
      end Log_Module_Dependency_Tree;

      function Get_Other_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref;
      --  Return the instance of the module whose Instance_Tag is Tag, initializing that module first if needed.

      procedure Initialize_One (C : Module_Maps.Cursor);
      --  Initialize the module at C, which initializes the modules it requests first, and add its instance to Result.

      function Get_Other_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref is
         Requester : constant Virtual_String := Initialization_Stack.Last_Element;
         C         : constant Module_Maps.Cursor := Find_Module (Tag);
      begin
         if not Has_Element (C) then
            Log
              ("Module dependency could not be resolved: "
               & (+Ada.Tags.Expanded_Name (Tag))
               & " requested by "
               & Requester
               & ". No active module has this instance tag. Initialization chain: "
               & (+Initialization_Stack'Image)
               & ".");

            raise Program_Error with "Module dependency resolution error, refer to log.";
         end if;

         Record_Dependency_Request (Requester, Tag);

         if Initialization_Stack.Contains (Key (C)) then
            declare
               Loop_Text : Virtual_String := Key (C);
            begin
               for I in Initialization_Stack.Find_Index (Key (C)) + 1 .. Initialization_Stack.Last_Index loop
                  Loop_Text := Loop_Text & " -> " & Initialization_Stack (I);
               end loop;

               Log ("Module dependency loop: " & Loop_Text & " -> " & Key (C) & ".");
            end;

            raise Program_Error with "Module dependency resolution error, refer to log.";
         end if;

         if not Result.Contains (Key (C)) then
            Initialize_One (C);
         end if;

         return Result (Key (C));
      end Get_Other_Instance;

      procedure Initialize_One (C : Module_Maps.Cursor) is
         Module_Name : constant Virtual_String := Key (C);

         function Get_Data return My_Modules.Module_Instance_Parent'Class
         with Post => Get_Data'Result in My_Modules.Module_Instance'Class;
         --  Initialize the module at C and return its instance data.

         function Get_Data return My_Modules.Module_Instance_Parent'Class is
         begin
            return Initialize_Module (Module_Name, Element (C), Get_Other_Instance'Access);
         end Get_Data;

         Ref : My_Modules.Module_Instance_Shared_Pointers.Ref := My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
      begin
         Initialization_Stack.Append (Module_Name);

         begin
            Ref.Set (Get_Data'Access);
         exception
            when others =>
               Initialization_Stack.Delete_Last;
               raise;
         end;

         Initialization_Stack.Delete_Last;

         if Ref.Get.Element'Tag /= Element (C).Instance_Tag then
            raise Program_Error
              with
                "Module "
                & Conversions.To_UTF_8_String (Module_Name)
                & " returned an instance of "
                & Ada.Tags.Expanded_Name (Ref.Get.Element'Tag)
                & " but its Instance_Tag is "
                & Ada.Tags.Expanded_Name (Element (C).Instance_Tag)
                & ".";
         end if;

         Result.Insert (Module_Name, Ref);
      end Initialize_One;
   begin
      for C in Modules.Iterate loop
         for Other in Modules.Iterate loop
            if Key (Other) /= Key (C) and then Element (Other).Instance_Tag = Element (C).Instance_Tag then
               raise Program_Error with "Duplicate module tag: " & Key (C)'Image & " and " & Key (Other)'Image;
            end if;
         end loop;
      end loop;

      for C in Modules.Iterate loop
         if not Result.Contains (Key (C)) then
            Initialize_One (C);
         end if;
      end loop;

      if Log_Dependency_Tree then
         Log_Module_Dependency_Tree;
      end if;

      return Result;
   end Initialize_Modules;

end Prunt.Controller_Helpers;
