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

with System.Storage_Elements;

private with Ada.Finalization;
private with Ada.Unchecked_Deallocation;
private with System;
private with System.Storage_Pools.Subpools;
private with Prunt.Dummy_Allocator;

generic
   type Element_Type (<>) is private;
   --  Copying or finalizing an element must not operate on the queue that is copying or holding it. For example, a
   --  copy made by Enqueue that enqueues to the same queue would queue its item ahead of the one being enqueued, whose
   --  node already takes the storage in front of it, but the storage is only reused in queue order.

   Storage_Size : System.Storage_Elements.Storage_Count;
   --  Storage for queued elements, in storage elements. Every queued element also takes a bookkeeping node and
   --  alignment padding from this storage, so Storage_Size / Element_Type'Max_Size_In_Storage_Elements is not the
   --  number of elements that fit. Use Minimum_Capacity to size a queue by element count.

   Minimum_Capacity : Natural := 0;
   --  Storage is added so that an empty queue can always hold this many elements, including their nodes and alignment
   --  padding, when none needs more than Element_Type'Max_Size_In_Storage_Elements. This is meant for a definite
   --  Element_Type, as that attribute is the size of every element of a definite type.
package Prunt.Bounded_Indefinite_Queues is

   --  pragma Preelaborate (Bounded_Indefinite_Queues);
   --  TODO: Uncomment above when we switch to GCC 16 where Ada.Unchecked_Deallocate_Subpool is preelaborated.

   type Queue is tagged private;

   Out_Of_Space_Error : exception;

   procedure Enqueue (This : in out Queue; New_Item : Element_Type);
   --  Raises Out_Of_Space_Error if there is no space for the element in the backing storage but there might be in
   --  the future. Raises Program_Error if there will never be space for the element in the backing storage, this may
   --  occur after a previous call raises Out_Of_Space_Error.

   function Can_Enqueue (This : in out Queue; New_Item : Element_Type; Count : Positive := 1) return Boolean;
   --  Return True if Count calls to Enqueue with New_Item would currently succeed without changing queue contents.
   --  Program_Error is propagated if New_Item can never fit in the backing storage.

   function Free_Storage (This : Queue) return System.Storage_Elements.Storage_Count;
   --  Return the free backing storage, in storage elements, that enqueues fill in order until the next dequeue: the
   --  longer of the free runs after the newest item and before the oldest, or the run between them once enqueues have
   --  wrapped round to the start of the storage. Enqueues with no dequeue between them succeed while their nodes and
   --  elements, each rounded up to a multiple of the larger of Standard'Maximum_Alignment and Element_Type'Alignment,
   --  total at most this. An empty queue has at least Storage_Size.

   procedure Dequeue (This : in out Queue; Item : out Element_Type)
   with Pre => not This.Is_Empty;
   --  Sets Item to the head element and removes it.

   procedure Dequeue (This : in out Queue)
   with Pre => not This.Is_Empty;
   --  Removes the head element without returning it.

   function Peek (This : Queue) return Element_Type
   with Pre => not This.Is_Empty;
   --  Returns the head element without removing it.

   procedure Clear (This : in out Queue);
   --  Remove every queued element and release its space for reuse.

   function Is_Empty (This : Queue) return Boolean;
   --  Return True when This contains no elements.

private

   use System.Storage_Elements;
   use System.Storage_Pools.Subpools;

   function Round_Up_Size (Size : Storage_Count; Alignment : Storage_Count) return Storage_Count
   is (Size + ((Alignment - (Size mod Alignment)) mod Alignment));
   --  Return the smallest multiple of Alignment that is not less than Size.

   package Subpool_Support is
      --  TODO: Do we really need subpools here of can we just use Prunt.Dummy_Allocator for everything?

      function Aligned_Address (Addr : System.Address; Alignment : Storage_Count) return System.Address;
      --  Return Addr, rounded up to multiple of Alignment.

      Local_Dummy_Pool : Prunt.Dummy_Allocator.Dummy_Pool_Type;

      type Queue_Elements_Root_Pool_Type is limited new Root_Storage_Pool_With_Subpools with null record;

      type Queue_Elements_Subpool is limited new Root_Subpool with record
         Start_Address : System.Address := System.Null_Address;
         --  The first address that may be returned as part of an allocation.
         --
         --  This is the element at the start of the backing storage, not the first address after the allocated region
         --  ends.

         End_Address : System.Address := System.Null_Address;
         --  The final address which may be returned as part of an allocation. If an allocation returns this address
         --  then it must only be for a single storage element.
         --
         --  This is the element at the end of the backing storage, not the last address before the allocated region
         --  starts.

         Current_Free : System.Address := System.Null_Address;
         --  The first address which has not been returned as part of an allocation. Can be past End_Address in the
         --  case of an allocation which exactly fills the buffer, in which case wrapping should be attempted.

         Head_Address : System.Address := System.Null_Address;
         --  The address of the head node. We can not allocate at or past this address as it is still in use. While an
         --  item is being added to an empty queue, this is the address of its new node.

         Last_Allocation_Address : System.Address := System.Null_Address;
         --  The address of the last allocation made from this subpool.
      end record;

      overriding
      function Create_Subpool (Pool : in out Queue_Elements_Root_Pool_Type) return not null Subpool_Handle;
      --  We never use this one. It will raise Program_Error.

      overriding
      procedure Allocate_From_Subpool
        (Pool                     : in out Queue_Elements_Root_Pool_Type;
         Storage_Address          : out System.Address;
         Size_In_Storage_Elements : Storage_Count;
         Alignment                : Storage_Count;
         Subpool                  : not null Subpool_Handle)
      with Pre => Subpool.all in Queue_Elements_Subpool;

      overriding
      procedure Deallocate_Subpool (Pool : in out Queue_Elements_Root_Pool_Type; Subpool : in out Subpool_Handle);

      Queue_Elements_Root_Pool : Queue_Elements_Root_Pool_Type := (Root_Storage_Pool_With_Subpools with null record);
      --  The one and only object of this type ever created.

      Queue_Elements_Subpool_Storage_Size : constant Storage_Count :=
        Round_Up_Size (Queue_Elements_Subpool'Max_Size_In_Storage_Elements, Standard'Maximum_Alignment);
   end Subpool_Support;

   use Subpool_Support;

   type Element_Access is access Element_Type
   with Storage_Pool => Queue_Elements_Root_Pool, Size => Standard'Address_Size;

   type Node;
   type Node_Access is access Node with Storage_Pool => Queue_Elements_Root_Pool, Size => Standard'Address_Size;

   type Node is record
      Next : Node_Access;
      --  Next node in the linked list, null if this is the last node (most recently enqueued).

      Element : Element_Access;
      --  Pointer to copy of data supplied to Enqueue.

      Allocation_Address : System.Address;
      --  The address returned by Allocate_From_Subpool when allocating this node. This is not necessarily equal to
      --  the address stored in Next as the compiler is allowed to add padding or a header.
   end record;

   Capacity_Alignment : constant Storage_Count :=
     Storage_Count'Max (Standard'Maximum_Alignment, Element_Type'Alignment);
   --  A multiple of the alignment of every node and element allocation, as alignments are powers of two.

   Minimum_Capacity_Storage_Size : constant Storage_Count :=
     (if Minimum_Capacity = 0
      then 0
      else
        Capacity_Alignment
        - 1
        + Storage_Count (Minimum_Capacity)
          * (Round_Up_Size (Node'Max_Size_In_Storage_Elements, Capacity_Alignment)
             + Round_Up_Size (Element_Type'Max_Size_In_Storage_Elements, Capacity_Alignment)));
   --  An empty queue allocates from the start of its storage without wrapping. Let P be the first multiple of
   --  Capacity_Alignment at or after the start, which is at most Capacity_Alignment - 1 storage elements after it.
   --  Each allocation then ends no later than P plus the size of every allocation so far rounded up to
   --  Capacity_Alignment, as the allocation before it ended no later than such a multiple of Capacity_Alignment,
   --  which is suitably aligned for it.
   --
   --  The element size is only evaluated when it is needed, as an indefinite Element_Type may have no useful maximum.

   Rounded_Storage_Size : constant Storage_Count :=
     Round_Up_Size
       (Round_Up_Size (Storage_Size, Standard'Maximum_Alignment)
        + Round_Up_Size (Node'Max_Size_In_Storage_Elements, Standard'Maximum_Alignment)
        + Minimum_Capacity_Storage_Size,
        Standard'Maximum_Alignment);
   --  A multiple of Standard'Maximum_Alignment, so the subpool placed after this storage is as aligned as the storage.

   Storage_Start_Padding : constant Storage_Count := Capacity_Alignment - Standard'Maximum_Alignment;
   --  The storage used for allocations starts at the first multiple of Capacity_Alignment in Queue.Storage, which is
   --  at most this far from its start as Queue.Storage is aligned to Standard'Maximum_Alignment.

   type Pooled_Subpool_Handle is access Queue_Elements_Subpool with Storage_Pool => Subpool_Support.Local_Dummy_Pool;

   pragma No_Strict_Aliasing (Pooled_Subpool_Handle);
   pragma No_Strict_Aliasing (Element_Access);
   pragma No_Strict_Aliasing (Node_Access);
   --  Needed because we are unchecked-converting from Address to Element_Access (see package body), which is a
   --  violation of the normal aliasing rules enforced by gcc.
   --
   --  This is copied from GNAT's Bounded_Indefinite_Holder implementation. It does not appear that it is actually
   --  required, but there should be no harm in keeping it.

   procedure Free is new Ada.Unchecked_Deallocation (Queue_Elements_Subpool, Pooled_Subpool_Handle);

   procedure Free is new Ada.Unchecked_Deallocation (Element_Type, Element_Access);

   procedure Free is new Ada.Unchecked_Deallocation (Node, Node_Access);

   type Aligned_Storage_Array is array (Storage_Offset range <>) of aliased Storage_Element
   with Component_Size => System.Storage_Unit, Alignment => Standard'Maximum_Alignment;

   type Queue is new Ada.Finalization.Controlled with record
      Head : Node_Access := null;
      --  The least recently enqueued node (next to be dequeued).

      Tail : Node_Access := null;
      --  The most recently enqueued node.

      Subpool : Pooled_Subpool_Handle := null;
      Storage : aliased Aligned_Storage_Array
        (1 .. Storage_Start_Padding + Rounded_Storage_Size + Queue_Elements_Subpool_Storage_Size);
      --  We place the subpool after the element storage to guarantee that Subpool.Current_Free will never overflow.
      --
      --  The storage used for allocations starts at a multiple of Capacity_Alignment, so every queue's storage has the
      --  same position relative to the boundaries of every allocation's alignment. Adjust copies at the old head's
      --  offset, so the copy only reproduces the old packing if the alignment padding is the same.
   end record
   with Preelaborable_Initialization => Element_Type'Preelaborable_Initialization;

   procedure Maybe_Initialize (This : in out Queue);
   --  Create This's embedded subpool if it has not yet been initialized.

   overriding
   procedure Adjust (This : in out Queue);
   --  Rebuild a copied queue so its nodes and elements reside in the copy's embedded storage.

   overriding
   procedure Finalize (This : in out Queue);
   --  Finalize queued elements and release the embedded subpool bookkeeping object.

end Prunt.Bounded_Indefinite_Queues;
