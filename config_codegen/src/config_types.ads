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

pragma Extensions_Allowed (On);

with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Indefinite_Ordered_Maps_With_Insertion_Order;
with VSS.Strings; use VSS.Strings;

package Config_Types is

   package String_Vectors is new Ada.Containers.Vectors (Positive, Virtual_String);

   type Unit_Data is record
      Conversion : Virtual_String;
      Display    : Virtual_String;
   end record;

   type Category_Data is record
      Id    : Virtual_String;
      Label : Virtual_String;
      Order : Natural := 0;
   end record;

   type Component_Data is record
      --  The members of this record represent the following parts of a record component declaration:
      --
      --  ... : `Type_Name` [range `Min` .. `Max`] := `Default` with
      --    [Annotate (Prunt_Config, Min, `Min`),]
      --    [Annotate (Prunt_Config, Max, `Max`),]
      --    [Annotate (Prunt_Config, Fixed_Kind, "`Fixed_Kind`"),]
      --    [Annotate (Prunt_Config, Options_Expr, "`Options_Expr`"),]
      --    [Annotate (Prunt_Config, Category, "`Id`", "`Label`", `Order`),]
      --    [Annotate (Prunt_Config, Present_When, "`Present_When`"),]
      --    [Annotate (Prunt_Config, Dynamic_Present_When, `Controller_Tag`, `Controller_Path`, "`Value`"
      --      [, "`Value`" ...]),]
      --    [Annotate (Prunt_Config, Schema_Default_Expr, "`Schema_Default_Expr`"),]
      --    [Annotate (Prunt_Config, Unit, "`Conversion_Unit`" [, "`Display_Unit`"])];
      --  -- `Description`
      --
      --  Min and Max annotations are used for ratios where a range can not be used.
      --
      --  The Fixed_Kind annotation is used when Type_Name refers to a record with discriminant which should have a
      --  value set by the expression contained within the string. Each run of `?` characters is replaced with an
      --  array index from the config tree. `?` refers to the innermost array index, `??` to its parent, and so on.
      --
      --  Options_Expr overrides the generated options expression for enum-backed discrete values.
      --
      --  Present_When conditionally includes the field in the generated schema and skips corresponding reader/setter
      --  code when false. Dynamic_Present_When always includes the field and attaches a UI presentation condition to
      --  it. Controller_Tag identifies the module instance type supplying the controller, Controller_Path names a
      --  parameterless function returning a typed Config_Path, and the remaining arguments are accepted controller
      --  values.
      --
      --  Schema_Default_Expr overrides the generated schema default expression.
      --  Category assigns a root component to a browser category, independently of its name or module owner.
      --  Components sharing an Id must use the same Label and Order. Lower Order values appear first.

      Experimental                : Boolean := False;
      --  Annotate => (Prunt_Config, Experimental) hides a component by default in the UI.
      Type_Name                   : Virtual_String;
      --  Type name is fully qualified.
      Default                     : Virtual_String;
      Description                 : Virtual_String;
      Category                    : Category_Data;
      Min                         : Virtual_String;
      Max                         : Virtual_String;
      Fixed_Kind                  : Virtual_String;
      Options_Expr                : Virtual_String;
      Present_When                : Virtual_String;
      Dynamic_Present_When_Tag    : Virtual_String;
      Dynamic_Present_When_Path   : Virtual_String;
      Dynamic_Present_When_Values : String_Vectors.Vector;
      Schema_Default_Expr         : Virtual_String;
      Unit                        : Unit_Data;
   end record;

   package Component_Data_Maps is new Indefinite_Ordered_Maps_With_Insertion_Order (Virtual_String, Component_Data);

   type Variant_Case_Data is record
      --  The members of this record represent the following parts of a record variant case:
      --
      --  type ... is record (...) is
      --     ...
      --     case ... is
      --        when ... =>
      --           --  `Description`
      --           `Components` --  Keys are component names.
      --     end case;
      --  end record with ...;

      Components  : Component_Data_Maps.Map;
      Description : Virtual_String;
   end record;

   package Variant_Case_Maps is new Indefinite_Ordered_Maps_With_Insertion_Order (Virtual_String, Variant_Case_Data);

   package Virtual_String_Maps is new Indefinite_Ordered_Maps_With_Insertion_Order (Virtual_String, Virtual_String);

   type Record_Data (Has_Variant : Boolean := False) is record
      --  The members of this record represent the following parts of a record declaration:
      --
      --  type ... is record [(`Discriminant` : `Discriminant_Type` := `Discriminant_Default`)] is
      --     --  Description
      --     `Components` --  Keys are component names.
      --     [case `Discriminant` is
      --        `Variants` --  Keys are choice lists.
      --     end case;]
      --  end record with
      --    [Annotate (Prunt_Config, Tabbed),] --  `Tabbed` is True if this annotation is present.
      --    Annotate (Prunt_Config, User_Config | Root_User_Config);

      Components  : Component_Data_Maps.Map;
      --  Does not include variant components.
      Description : Virtual_String;
      Tabbed      : Boolean;
      case Has_Variant is
         when False =>
            null;

         when True =>
            Discriminant_Type    : Virtual_String;
            --  Type name is fully qualified.
            Discriminant         : Virtual_String;
            Discriminant_Default : Virtual_String;
            Variants             : Variant_Case_Maps.Map;
      end case;
   end record;

   type Enum_Data is record
      Experimental : String_Vectors.Vector;
      --  Annotate => (Prunt_Config, Experimental, "Literal") marks a variant choice.

      --  Keys are enum literal names. Values are expressions controlling whether the literal is present in the
      --  generated schema.
      Present_When : Virtual_String_Maps.Map;
   end record;

   type Array_Data is record
      --  The members of this record represent the following parts of an array declaration:
      --
      --  type ... is array (`Index_Type`) of `Element_Type` with
      --    [Annotate (Prunt_Config, Tabbed),] --  `Tabbed` is True if this annotation is present.
      --    [Annotate (Prunt_Config, Present_When, "`Present_When`"),]
      --      Above applies to each element, `Index_?` may be used in the expression.
      --    Annotate (Prunt_Config, User_Config);
      --
      --  TODO: Add support for ranges on Index_Type.
      --
      --  TODO: Add support for ranges on Element_Type.

      Index_Type   : Virtual_String;
      --  Type name is fully qualified.
      Element_Type : Virtual_String;
      --  Type name is fully qualified.
      Tabbed       : Boolean;
      Present_When : Virtual_String;
      Min          : Virtual_String;
      Max          : Virtual_String;
   end record;

   type Primitive_Type_Kind is (Boolean_Kind, String_Kind, Integer_Kind, Float_Kind, Ratio_Kind);

   type Boolean_Data is record
      --  Boolean types are currently hardcoded rather than being parsed.
      null;
   end record;

   type String_Data is record
      --  String types are currently hardcoded rather than being parsed.
      null;
   end record;

   type Ratio_Data is record
      --  Ratio types are currently hardcoded rather than being parsed.

      Unit : Unit_Data;
   end record;

   type Float_Data is record
      --  The members of this record represent the following parts of a float declaration:
      --
      --  [sub]type ... is [digits ... | type_name] [range `Min` .. `Max`] with
      --    [Annotate (Prunt_Config, Unit, "`Conversion_Unit`" [, "`Display_Unit`"]),]
      --    [Annotate (Prunt_Config, User_Config)]; --  Not required if units are specified.
      --
      --  Ratio types are currently hardcoded rather than being parsed.

      Unit : Unit_Data;
   end record;

   type Integer_Data is record
      --  The members of this record represent the following parts of an integer declaration:
      --
      --  [sub]type ... is [type_name | range `Min` .. `Max`] with
      --    [Annotate (Prunt_Config, Unit, "`Conversion_Unit`" [, "`Display_Unit`"]),]
      --    [Annotate (Prunt_Config, User_Config)]; --  Not required if units are specified.
      --
      --  Config data holds an integer as it is, so `Conversion_Unit` must be "" or "1" and only `Display_Unit` has an
      --  effect. Any other conversion is a generation error, as dividing by it would lose every value which is not a
      --  multiple of it. Unit.Conversion is therefore always "".

      Unit : Unit_Data;
   end record;

   type Config_Kind is
     (Record_Kind, Array_Kind, Enum_Kind, Boolean_Kind, String_Kind, Integer_Kind, Float_Kind, Ratio_Kind);

   type Config_Type (Kind : Config_Kind := Record_Kind) is record
      case Kind is
         when Record_Kind =>
            Record_Value : Record_Data;

         when Array_Kind =>
            Array_Value : Array_Data;

         when Enum_Kind =>
            Enum_Value : Enum_Data;

         when Boolean_Kind =>
            Boolean_Value : Boolean_Data;

         when String_Kind =>
            String_Value : String_Data;

         when Float_Kind =>
            Float_Value : Float_Data;

         when Integer_Kind =>
            Integer_Value : Integer_Data;

         when Ratio_Kind =>
            Ratio_Value : Ratio_Data;
      end case;
   end record;

   package Config_Maps is new Indefinite_Ordered_Maps_With_Insertion_Order (Virtual_String, Config_Type);

   type Gcode_Argument_Kind is (Integer_Kind, Float_Kind, String_Kind, No_Value_Kind, Not_Present_Kind);

   type Gcode_Argument_Kind_Set is array (Gcode_Argument_Kind) of Boolean;

   type Gcode_Argument_Data is record
      Type_Name   : Virtual_String;
      Default     : Virtual_String;
      Description : Virtual_String;
      Arg_Kinds   : Gcode_Argument_Kind_Set;
   end record;

   package Gcode_Argument_Maps is new
     Indefinite_Ordered_Maps_With_Insertion_Order (Virtual_String, Gcode_Argument_Data);

   type Gcode_Command_Data is record
      Name         : Virtual_String;
      Arguments    : Gcode_Argument_Maps.Map;
      Has_This     : Boolean := False;
      Has_Self_Ref : Boolean := False;
      Has_Planner  : Boolean := False;
      Description  : Virtual_String;
   end record;

   type Gcode_Key is record
      Letter : Virtual_String;
      Number : Integer;
   end record;

   function "<" (Left, Right : Gcode_Key) return Boolean
   is (Left.Letter < Right.Letter or else (Left.Letter = Right.Letter and then Left.Number < Right.Number));

   package Gcode_Command_Vectors is new Ada.Containers.Vectors (Positive, Gcode_Command_Data);

   package Gcode_Command_Maps is new
     Ada.Containers.Ordered_Maps
       (Key_Type     => Gcode_Key,
        Element_Type => Gcode_Command_Vectors.Vector,
        "="          => Gcode_Command_Vectors."=");

   type Status_Kind is (Real_Status, Integer_Status, Boolean_Status, String_Status);

   type Status_Value_Data is record
      --  One status value: a component of a status group record, or the elements of a status group array.
      --
      --  `Ident` : `Type_Name` with
      --    [Annotate (Prunt_Config, Unit, "`Unit`"),]
      --    [Annotate (Prunt_Config, Status_Name, "`Name`"),]
      --    [Annotate (Prunt_Config, Present_When, "`Present_When`")]; --  Only for an array group.
      --  -- `Description`
      --
      --  The type is Boolean, Virtual_String, an integer type or a float type, which gives Kind. Name defaults to
      --  Ident with underscores as spaces and every later word that is a capital followed by lower-case letters in
      --  lower case, so Pause_Waits_For_Resume is "Pause waits for resume" and Short_To_VS_Phase_A is
      --  "Short to VS phase A". In an array group's Description each `?` stands for the element's index image.
      Ident       : Virtual_String;
      Name        : Virtual_String;
      Kind        : Status_Kind := Real_Status;
      Unit        : Virtual_String;
      Description : Virtual_String;
   end record;

   package Status_Value_Vectors is new Ada.Containers.Vectors (Positive, Status_Value_Data);

   type Status_Group_Data is record
      --  A component of the type declared with Annotate => (Prunt_Config, Root_Status). Its type is either a record,
      --  whose components are the group's values, or an array indexed by a discrete type, which has one value for each
      --  index, named by the index's image.
      Ident        : Virtual_String;
      Name         : Virtual_String;
      Is_Array     : Boolean := False;
      Values       : Status_Value_Vectors.Vector;
      --  The values of a record group.
      Element      : Status_Value_Data;
      --  The values of an array group, with the group component's unit and description.
      Index_Type   : Virtual_String;
      --  The index type of an array group, as written in the array type.
      Present_When : Virtual_String;
      --  An expression in Index, the index of an array group's value, that is False for a value the group leaves out.
      --  A group left with no values is left out of the status.
   end record;

   package Status_Group_Vectors is new Ada.Containers.Vectors (Positive, Status_Group_Data);

   type Module_Data is record
      Name                   : Virtual_String;
      Filename               : Virtual_String;
      Root_Type              : Virtual_String;
      Config                 : Config_Maps.Map;
      Gcode_Commands         : Gcode_Command_Maps.Map;
      Instance_Type          : Virtual_String;
      --  The type declared with Annotate => (Prunt_Config, Module_Instance), or "" if there is none. When there is
      --  one, the module does not declare its Module type: the generator writes it, with every primitive the
      --  controller calls, in a Registration child, and the config conversions in a private Config_Conversions child.
      Constructor            : Virtual_String;
      --  The function declared with Annotate => (Prunt_Config, Module_Constructor), or "" if there is none, in which
      --  case Initialize returns a default-initialized instance. The function returns My_Modules.Module_Instance'Class
      --  (a private function returning the instance type itself would be a primitive with a controlling result, which
      --  Ada forbids there) and takes any of the parameters named in Constructor_Parameters.
      Constructor_Parameters : String_Vectors.Vector;
      --  The names of the constructor's parameters, each one of Parsed_Config (the module's root config record),
      --  Config_Data, Report_Config_Error, Status_Emitter and Get_Other_Instance.
      Status_Groups          : Status_Group_Vectors.Vector;
      --  The components of the type declared with Annotate => (Prunt_Config, Root_Status), or empty if the module has
      --  no status. The generator writes the module's Status_Schema from them, and a Status_Keys child that returns
      --  a typed key for every value.
      Schema_Version         : Positive := 1;
      --  The version given by Annotate => (Prunt_Config, Schema_Version, N) on the Root_User_Config type, or 1.
      Migrate_Config         : Virtual_String;
      --  The procedure declared with Annotate => (Prunt_Config, Migrate_Config), or "" if there is none. It takes
      --  (Old_Version : Config.Config_Schema_Version; Data : in out Config.Config_Data), and the generated Module's
      --  Migrate_Config calls it when a saved config has an older Schema_Version.
   end record;

   package Module_Data_Vectors is new Ada.Containers.Vectors (Positive, Module_Data);

end Config_Types;
