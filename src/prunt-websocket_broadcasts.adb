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

package body Prunt.WebSocket_Broadcasts is

   use Ada.Strings.Unbounded;
   use Item_Lists;

   function Item_Size (Next : Item) return Long_Long_Integer
   is (Entry_Overhead
       + (if Next.Kind = Literal then Long_Long_Integer (Ada.Strings.Unbounded.Length (Next.Text)) else Notice_Size));
   --  The size that Next adds to the queue, in a wider type, as a message can be as long as Natural'Last.

   function Fits (This : Queue; Added : Item; Removed : Long_Long_Integer; Limit : Natural) return Boolean
   is (Long_Long_Integer (This.Items_Size) - Removed + Item_Size (Added) <= Long_Long_Integer (Limit));
   --  Return True if the queue stays within Limit when items of size Removed are removed from it and Added is added.

   procedure Append (This : in out Queue; New_Item : Item; Position : out Cursor);
   --  Add New_Item at the end of the queue, which it must fit in, and set Position to it.

   procedure Count_Drop (Notice : in out Item);
   --  Count one more dropped message in Notice.

   procedure Append (This : in out Queue; New_Item : Item; Position : out Cursor) is
   begin
      This.Items.Insert (Before => No_Element, New_Item => New_Item, Position => Position);
      This.Items_Size := @ + Natural (Item_Size (New_Item));
   end Append;

   procedure Count_Drop (Notice : in out Item) is
   begin
      if Notice.Dropped < Natural'Last then
         Notice.Dropped := @ + 1;
      end if;
   end Count_Drop;

   procedure Push (This : in out Queue; Message : String; Overflowed : out Boolean) is
      New_Item : constant Item := (Kind => Literal, Text => To_Unbounded_String (Message), others => <>);
      Position : Cursor;
   begin
      Overflowed := not Fits (This, New_Item, Removed => 0, Limit => This.Size_Limit);
      if not Overflowed then
         Append (This, New_Item, Position);
      end if;
   end Push;

   procedure Push_Log (This : in out Queue; Message : String; Overflowed : out Boolean) is
      New_Item : constant Item := (Kind => Literal, Text => To_Unbounded_String (Message), others => <>);
      Notice   : constant Item := (Kind => Log_Notice, Dropped => 1, others => <>);
      Position : Cursor;
   begin
      Overflowed := False;

      if Fits (This, New_Item, Removed => 0, Limit => This.Dispensable_Size_Limit) then
         Append (This, New_Item, Position);
      elsif Has_Element (This.Log_Notice) then
         Count_Drop (This.Items (This.Log_Notice));
      elsif Fits (This, Notice, Removed => 0, Limit => This.Size_Limit) then
         Append (This, Notice, This.Log_Notice);
      else
         Overflowed := True;
      end if;
   end Push_Log;

   procedure Push_Output (This : in out Queue; Command : Gcode_Command_ID; Message : String; Overflowed : out Boolean)
   is
      New_Item : constant Item := (Kind => Literal, Text => To_Unbounded_String (Message), others => <>);
      Notice   : constant Item := (Kind => Output_Notice, Command => Command, Dropped => 1, others => <>);
      Existing : constant Notice_Maps.Cursor := This.Output_Notices.Find (Command);
      Position : Cursor;
   begin
      Overflowed := False;

      if Fits (This, New_Item, Removed => 0, Limit => This.Dispensable_Size_Limit) then
         Append (This, New_Item, Position);
      elsif Notice_Maps.Has_Element (Existing) then
         Count_Drop (This.Items (Notice_Maps.Element (Existing)));
      elsif Fits (This, Notice, Removed => 0, Limit => This.Size_Limit) then
         Append (This, Notice, Position);
         This.Output_Notices.Insert (Command, Position);
      else
         Overflowed := True;
      end if;
   end Push_Output;

   procedure Push_Wizard_State (This : in out Queue; Message : String; Overflowed : out Boolean) is
      New_Item : constant Item := (Kind => Literal, Text => To_Unbounded_String (Message), others => <>);
      Replaced : constant Long_Long_Integer :=
        (if Has_Element (This.Wizard_State) then Item_Size (Element (This.Wizard_State)) else 0);
   begin
      Overflowed := not Fits (This, New_Item, Removed => Replaced, Limit => This.Size_Limit);

      if not Overflowed then
         if Has_Element (This.Wizard_State) then
            This.Items_Size := @ - Natural (Replaced);
            This.Items.Delete (This.Wizard_State);
         end if;
         Append (This, New_Item, This.Wizard_State);
      end if;
   end Push_Wizard_State;

   procedure Push_Start_Time (This : in out Queue; Overflowed : out Boolean) is
      New_Item : constant Item := (Kind => Start_Time, others => <>);
   begin
      Overflowed := False;

      if not Has_Element (This.Start_Time) then
         if Fits (This, New_Item, Removed => 0, Limit => This.Size_Limit) then
            Append (This, New_Item, This.Start_Time);
         else
            Overflowed := True;
         end if;
      end if;
   end Push_Start_Time;

   procedure Take (This : in out Queue; Next : out Item) is
      First : constant Cursor := This.Items.First;
   begin
      Next := Element (First);

      case Next.Kind is
         when Literal       =>
            if First = This.Wizard_State then
               This.Wizard_State := No_Element;
            end if;

         when Start_Time    =>
            This.Start_Time := No_Element;

         when Log_Notice    =>
            This.Log_Notice := No_Element;

         when Output_Notice =>
            --  A command has at most one notice queued, so this is the one recorded for it.
            This.Output_Notices.Delete (Next.Command);
      end case;

      This.Items_Size := @ - Natural (Item_Size (Next));
      This.Items.Delete_First;
   end Take;

   procedure Clear (This : in out Queue) is
   begin
      This.Items.Clear;
      This.Items_Size := 0;
      This.Log_Notice := No_Element;
      This.Output_Notices.Clear;
      This.Wizard_State := No_Element;
      This.Start_Time := No_Element;
   end Clear;

end Prunt.WebSocket_Broadcasts;
