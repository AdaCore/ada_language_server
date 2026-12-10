------------------------------------------------------------------------------
--                         Language Server Protocol                         --
--                                                                          --
--                     Copyright (C) 2018-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
------------------------------------------------------------------------------
--
--  This package provides types to support completions in Ada Language server.

with Ada.Containers.Hashed_Maps;
with Ada.Strings.Hash_Case_Insensitive;

with Langkit_Support.Slocs;
with Langkit_Support.Text;
with Libadalang.Analysis;
with Libadalang.Common;

with VSS.Strings;

limited with LSP.Ada_Contexts;
limited with LSP.Ada_Documents;
limited with LSP.Ada_Handlers;
limited with LSP.Ada_Completions.Filters;

with LSP.Structures;

package LSP.Ada_Completions is

   function Hash
     (Name : Libadalang.Analysis.Defining_Name) return Ada.Containers.Hash_Type
   is (Ada.Strings.Hash_Case_Insensitive
         (Langkit_Support.Text.To_UTF8 (Name.Full_Sloc_Image)));

   function Is_Full_Sloc_Equal
     (Left, Right : Libadalang.Analysis.Defining_Name) return Boolean;
   --  Compare the two nodes using full sloc image (filename + sloc). Needed
   --  for completion, since LAL can return several times the same declaration
   --  and specially subprograms from generic instantiations.

   subtype Completion_Item_Weight_Type is Integer range 0 .. 100;
   --  Type representing the weight returned by LAL for each completion item.
   --  Used to sort them accordingly on the client-side.

   type Name_Information is record
      Is_Dot_Call : Boolean;
      --  True if we are dealing with a dotted call.

      Is_Visible : Boolean;
      --  True if the item is visible from the withed/used packages, False
      --  otherwise.

      Use_Snippets : Boolean;
      --  True if it's a snippet completion item.

      Pos : Integer := -1;
      --  The position of the item in the fully computed completion list. Used
      --  for sorting properly the items on client-side.

      Weight : Completion_Item_Weight_Type := 0;
      --  The completion item's weight. Used for sorting on the client-side.
   end record;

   package Completion_Maps is new Ada.Containers.Hashed_Maps
     (Key_Type        => Libadalang.Analysis.Defining_Name,
      Element_Type    => Name_Information,
      Hash            => Hash,
      Equivalent_Keys => Is_Full_Sloc_Equal,
      "="             => "=");

   type Completion_Result_Kind is (Name_Map, Completion_List);

   type Completion_Result (Kind : Completion_Result_Kind := Name_Map) is record
      case Kind is
         when Name_Map =>
            Name_Map : Completion_Maps.Map;
            --  Name_Map works for defining name completions to create snippets
            --  and to avoid duplicates.

         when Completion_List =>
            Completion_List : LSP.Structures.CompletionItem_Vector;
            --  Completion list works for completions other then defining name
      end case;
   end record;

   type Completion_Provider is abstract tagged limited null record;

   procedure Propose_Completion
     (Self   : Completion_Provider;
      Sloc   : Langkit_Support.Slocs.Source_Location;
      Token  : Libadalang.Common.Token_Reference;
      Node   : Libadalang.Analysis.Ada_Node;
      Filter : in out LSP.Ada_Completions.Filters.Filter;
      Result : out Ada_Completions.Completion_Result)
   is abstract;
   --  Populate Result with completions for given Source_Location. The Token's
   --  span encloses Sloc-1, but not Sloc itself.
   --
   --  Example: abc|;  or abc|<space>
   --  Cursor:     ^         ^
   --  Consider `abc;` or `abc<space>` and Sloc is a character after `c`, then
   --  Token is `abc`, because a user expects it to be completed.
   --  The Node is immediate enclosing AST node for the token.
   --  The Filter could be used to quick check common completion contexts.

   procedure Write_Completions
     (Handler                   : in out LSP.Ada_Handlers.Message_Handler;
      Context                   : in out LSP.Ada_Contexts.Context;
      Document                  : LSP.Ada_Documents.Document;
      Position                  : LSP.Structures.Position;
      Token                     : Libadalang.Common.Token_Reference;
      Node                      : Libadalang.Analysis.Ada_Node;
      Names                     : Completion_Maps.Map;
      Named_Notation_Threshold  : Natural;
      Compute_Doc_And_Details   : Boolean;
      Has_Label_Details_Support : Boolean;
      Result                    : in out LSP.Structures.CompletionItem_Vector);
   --  Convert Names completions into LSP completion items' results.
   --  Position is the cursor location for completions after a dot or whitespace.
   --  Named_Notation_Threshold defines the number of parameters/components at
   --  which point named notation is used for subprogram/aggregate completion
   --  snippets.
   --  If Compute_Doc_And_Details is True, the 'detail' and 'documentation'
   --  fields for all the resulting completion items will be computed
   --  immediately, which might take time.
   --  Has_Label_Details_Support is True when the client supports
   --  labelDetails, which are displayed next to the completion item labels.

   function Snippet_Placeholder
     (Number : Positive;
      Text   : VSS.Strings.Virtual_String) return VSS.Strings.Virtual_String;
   --  Build ${Number:Text}, or a bare $Number when Text is empty.

   function Finish_Snippet
     (Text : VSS.Strings.Virtual_String) return VSS.Strings.Virtual_String;
   --  Append the final $0 tab stop after the complete call or aggregate.

   procedure Prepare_Completion
     (Document : LSP.Ada_Documents.Document;
      Prefix   : VSS.Strings.Virtual_String;
      Offset   : Natural;
      Span     : LSP.Structures.A_Range;
      Result   : in out LSP.Structures.CompletionItem);
   --  Insert the raw completion over Span and attach the common command to
   --  format it after insertion. Preserve any auto-import command arguments.
   --  Prefix is empty when the snippet already includes the complete call.
   --  Offset is the zero-based character column, not an LSP UTF-16 column.

   procedure Set_Completion_Item_Documentation
     (Handler                 : in out LSP.Ada_Handlers.Message_Handler;
      Context                 : in out LSP.Ada_Contexts.Context;
      Name                    : Libadalang.Analysis.Defining_Name;
      Item                    : in out LSP.Structures.CompletionItem;
      Compute_Doc_And_Details : Boolean);
   --  Either set the item documentation and details or setup it to produce
   --  them for the Completion_Resolve request.

   type Completion_Provider_Access is
     access all LSP.Ada_Completions.Completion_Provider'Class;

   type Completion_Provider_List is
     array (Positive range <>) of Completion_Provider_Access;

private

   function Skip_Dotted_Names
     (Node : Libadalang.Analysis.Ada_Node) return Libadalang.Analysis.Ada_Node;
   --  While Node.Kind is the Dotted_Name go up.

   function Is_End_Token
     (Token : Libadalang.Common.Token_Reference) return Boolean;
   --  Check if Token is <end>.

end LSP.Ada_Completions;
