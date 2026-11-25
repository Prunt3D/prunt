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

with Ada.Strings.Unbounded;

private with Ada.Containers.Doubly_Linked_Lists;
private with Ada.Containers.Ordered_Maps;

package Prunt.WebSocket_Broadcasts is

   --  The messages that the web server has queued for every WebSocket client but not yet sent. One task sends each
   --  message to every client in turn, so messages that are queued faster than it sends them wait here, and the queue
   --  bounds the memory they take:
   --
   --  * Log messages and command output are dispensable. One that would take the queue past Dispensable_Size_Limit is
   --    dropped, and a notice queued in its place counts every message of its kind dropped until the notice is taken:
   --    one notice for log messages and one for each command's output, which comes before that command's end.
   --  * A wizard state replaces the one still queued, as each is a whole snapshot of the run.
   --  * A start time is not queued while one still is, as it is read when it is taken.
   --  * Everything else, such as a command's start and end, is always queued unless that would take the queue past
   --    Size_Limit. Only a sender that has stopped sending lets the queue grow that far, as everything dispensable
   --    stops at the lower limit. The caller must then empty the queue and close every client, so that a client never
   --    stays connected after missing such a message.
   --
   --  The size of the queue is the length of its messages plus Entry_Overhead for each entry, and Notice_Size for each
   --  start time or notice.

   Entry_Overhead : constant := 64;
   --  An allowance for the memory that an entry takes besides its message, so that the limits also bound the memory
   --  of many short messages.

   Notice_Size : constant := 256;
   --  At least the length of a start time or notice once the web server has made it into a message.

   type Item_Kind is (Literal, Start_Time, Log_Notice, Output_Notice);

   type Item is record
      Kind    : Item_Kind := Literal;
      Text    : Ada.Strings.Unbounded.Unbounded_String;
      --  The message to send, for Literal.
      Command : Gcode_Command_ID := Gcode_Command_ID'First;
      --  The command whose output was dropped, for Output_Notice.
      Dropped : Natural := 0;
      --  How many messages were dropped, for Log_Notice and Output_Notice. It stops at Natural'Last.
   end record;
   --  Something taken from the queue for the sender to send. Start_Time stands for the current server start time,
   --  which the sender reads as it takes the item.

   type Queue
     (Dispensable_Size_Limit : Natural;
      Size_Limit             : Natural)
   is
     tagged limited private
   with Default_Initial_Condition => Queue.Is_Empty and then Queue.Size = 0;
   --  Dispensable_Size_Limit should be well below Size_Limit, so that a burst of dispensable messages leaves room for
   --  what can not be dropped.

   procedure Push (This : in out Queue; Message : String; Overflowed : out Boolean)
   with Pre => Message'Length > 0;
   --  Queue Message, which can not be dropped. Overflowed is True, and the queue unchanged, when it does not fit.

   procedure Push_Log (This : in out Queue; Message : String; Overflowed : out Boolean)
   with Pre => Message'Length > 0;
   --  Queue the log message Message, or drop it and count it in the queued log notice, which is queued first if there
   --  is none. Overflowed is True, and the queue unchanged, when Message is dropped and the new notice does not fit.

   procedure Push_Output (This : in out Queue; Command : Gcode_Command_ID; Message : String; Overflowed : out Boolean)
   with Pre => Message'Length > 0;
   --  As Push_Log, for Message, an output update of Command, and the output notice of Command.

   procedure Push_Wizard_State (This : in out Queue; Message : String; Overflowed : out Boolean)
   with Pre => Message'Length > 0;
   --  Remove the queued wizard state, if any, and queue Message, a newer one. Overflowed is True, and the queue
   --  unchanged, when Message does not fit in place of the removed one.

   procedure Push_Start_Time (This : in out Queue; Overflowed : out Boolean);
   --  Queue the current start time, unless it is already queued. Overflowed is True, and the queue unchanged, when it
   --  does not fit.

   procedure Take (This : in out Queue; Next : out Item)
   with Pre => not This.Is_Empty;
   --  Remove the oldest item and return it.

   procedure Clear (This : in out Queue)
   with Post => This.Is_Empty and then This.Size = 0;
   --  Remove every item.

   function Is_Empty (This : Queue) return Boolean;

   function Size (This : Queue) return Natural;
   --  The size of the queued items, as described at the top of this package.

private

   package Item_Lists is new Ada.Containers.Doubly_Linked_Lists (Item);

   package Notice_Maps is new
     Ada.Containers.Ordered_Maps
       (Key_Type     => Gcode_Command_ID,
        Element_Type => Item_Lists.Cursor,
        "="          => Item_Lists."=");

   type Queue
     (Dispensable_Size_Limit : Natural;
      Size_Limit             : Natural)
   is tagged limited record
      Items          : aliased Item_Lists.List;
      Items_Size     : Natural := 0;
      Log_Notice     : Item_Lists.Cursor := Item_Lists.No_Element;
      --  The queued log notice, if any.
      Output_Notices : Notice_Maps.Map;
      --  The queued output notice of each command that has one.
      Wizard_State   : Item_Lists.Cursor := Item_Lists.No_Element;
      --  The queued wizard state, if any.
      Start_Time     : Item_Lists.Cursor := Item_Lists.No_Element;
      --  The queued start time, if any.
   end record;

   function Is_Empty (This : Queue) return Boolean
   is (This.Items.Is_Empty);

   function Size (This : Queue) return Natural
   is (This.Items_Size);

end Prunt.WebSocket_Broadcasts;
