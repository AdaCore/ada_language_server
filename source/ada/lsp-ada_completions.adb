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

with Ada.Containers.Hashed_Sets;

with VSS.Characters.Latin;
with VSS.Strings.Character_Iterators;
with VSS.Strings.Conversions;
with VSS.Strings.Formatters.Integers;
with VSS.Strings.Formatters.Strings;
with VSS.Strings.Hash;
with VSS.Strings.Templates;
with VSS.Strings; use VSS.Strings;

with LSP.Ada_Configurations;
with LSP.Ada_Contexts;
with LSP.Ada_Documentation;
with LSP.Ada_Documents;
with LSP.Ada_Handlers.Formatting;
with LSP.Ada_Handlers.Refactor.Auto_Import;
with LSP.Enumerations;
with LSP.Formatters.Texts;
with LSP.Structures.LSPAny_Vectors;
with LSP.Utils;

package body LSP.Ada_Completions is

   function To_Completion_Kind
     (K : LSP.Enumerations.SymbolKind)
      return LSP.Enumerations.CompletionItemKind
   is (case K is
         when LSP.Enumerations.A_Function => LSP.Enumerations.A_Function,
         when LSP.Enumerations.Field      => LSP.Enumerations.Field,
         when LSP.Enumerations.Variable   => LSP.Enumerations.Variable,
         when LSP.Enumerations.A_Package  => LSP.Enumerations.Module,
         when LSP.Enumerations.Module     => LSP.Enumerations.Module,
         when LSP.Enumerations.Class      => LSP.Enumerations.Class,
         when LSP.Enumerations.Struct     => LSP.Enumerations.Class,
         when LSP.Enumerations.Number     => LSP.Enumerations.Value,
         when LSP.Enumerations.Enum       => LSP.Enumerations.Enum,
         when LSP.Enumerations.String     => LSP.Enumerations.Value,
         when LSP.Enumerations.A_Constant => LSP.Enumerations.Value,
         when others                      => LSP.Enumerations.Reference);
   --  Convert a SymbolKind to a CompletionItemKind.
   --  TODO: It might be better to have a unified kind, and then convert to
   --  specific kind types, but for the moment this is good enough.

   function Create_Auto_Import_Command
     (Context : LSP.Ada_Contexts.Context;
      Node    : Libadalang.Analysis.Ada_Node;
      Name    : Libadalang.Analysis.Defining_Name;
      Where   : LSP.Structures.TextDocumentPositionParams)
      return LSP.Structures.Command_Optional;
   --  Create the needed command to add the missing with-clause/qualifier
   --  when accepting an invisible completion item.

   function Compute_Completion_Item
     (Handler                   : in out LSP.Ada_Handlers.Message_Handler;
      Context                   : in out LSP.Ada_Contexts.Context;
      Name                      : Libadalang.Analysis.Defining_Name;
      Label                     : VSS.Strings.Virtual_String;
      Command                   : LSP.Structures.Command_Optional;
      Use_Snippets              : Boolean;
      Compute_Doc_And_Details   : Boolean;
      Has_Label_Details_Support : Boolean;
      Named_Notation_Threshold  : Natural;
      Is_Dot_Call               : Boolean;
      Is_Visible                : Boolean;
      Pos                       : Integer;
      Weight                    : Ada_Completions.Completion_Item_Weight_Type)
      return LSP.Structures.CompletionItem;
   --  Compute a completion item.
   --  Node is the node from which the completion starts (e.g: 'A' in 'A.').
   --  BD is the basic declaration and Label is the defining name text
   --  that should be used to compute the completion item.
   --  When Use_Snippets is True, subprogram completion items are computed
   --  as snippets that list all the subprogram's formal parameters.
   --  Has_Label_Details_Support is set to True when the client supports
   --  label details. If supported, it is used to display the defining name's
   --  fully qualified name.
   --  Named_Notation_Threshold defines the number of parameters at which point
   --  named notation is used for subprogram completion snippets.
   --  Is_Dot_Call is used to know if we should omit the first parameter
   --  when computing subprogram snippets.
   --  Weight is used for sorting: items with an higher weight will be placed
   --  at the top.
   --  Completions_Count is the total number of completion items.

   function Compute_Completion_Item
     (Handler                   : in out LSP.Ada_Handlers.Message_Handler;
      Context                   : in out LSP.Ada_Contexts.Context;
      Name                      : Libadalang.Analysis.Defining_Name;
      Label                     : VSS.Strings.Virtual_String;
      Command                   : LSP.Structures.Command_Optional;
      Use_Snippets              : Boolean;
      Compute_Doc_And_Details   : Boolean;
      Has_Label_Details_Support : Boolean;
      Named_Notation_Threshold  : Natural;
      Is_Dot_Call               : Boolean;
      Is_Visible                : Boolean;
      Pos                       : Integer;
      Weight                    : Ada_Completions.Completion_Item_Weight_Type)
      return LSP.Structures.CompletionItem
   is
      package Weight_Formatters renames VSS.Strings.Formatters.Integers;

      Item           : LSP.Structures.CompletionItem;
      Subp_Spec_Node : Libadalang.Analysis.Base_Subp_Spec;

      Last_Weight : constant Ada_Completions.Completion_Item_Weight_Type :=
        Ada_Completions.Completion_Item_Weight_Type'Last;

      Unit_Full_Qual_Name : constant VSS.Strings.Virtual_String :=
        VSS.Strings.To_Virtual_String
          (Name.P_Enclosing_Compilation_Unit.P_Decl.P_Fully_Qualified_Name);
      --  The fully qualified name of the completion item symbol's unit.

      function Get_Sort_Text
        (Base_Label : VSS.Strings.Virtual_String)
         return VSS.Strings.Virtual_String;
      --  Return a suitable sortText according to the completion item's
      --  visibility and position in the completion list.

      -------------------
      -- Get_Sort_Text --
      -------------------

      function Get_Sort_Text
        (Base_Label : VSS.Strings.Virtual_String)
         return VSS.Strings.Virtual_String is
      begin
         return Sort_Text : VSS.Strings.Virtual_String do

            Sort_Text :=
              VSS.Strings.Templates.Format
                ("{:02}&{:05}{}",
                 Weight_Formatters.Image (Last_Weight - Weight),
                 Weight_Formatters.Image (Pos),
                 VSS.Strings.Formatters.Strings.Image (Base_Label));

            if not Is_Visible then
               Sort_Text.Prepend ('~');
            end if;
         end return;
      end Get_Sort_Text;

   begin
      Item.label := Label;
      Item.command := Command;

      Item.kind :=
        (True,
         To_Completion_Kind (LSP.Utils.Get_Decl_Kind (Name.P_Basic_Decl)));

      --  When the client supports it, show the fully qualified name
      --  via completion item label details.
      if Has_Label_Details_Support then
         Item.labelDetails :=
           (Is_Set => True,
            Value  =>
              (description => Unit_Full_Qual_Name,
               others      => <>));
      end if;

      if not Is_Visible then
         Item.insertText := Label;
         Item.label.Append (" (invisible)");
         Item.filterText := Label;
      end if;

      Item.sortText := Get_Sort_Text (Label);

      Set_Completion_Item_Documentation
        (Handler                 => Handler,
         Context                 => Context,
         Name                    => Name,
         Item                    => Item,
         Compute_Doc_And_Details => Compute_Doc_And_Details);

      --  Return immediately if we should not use snippets (e.g: completion for
      --  invisible symbols).
      if not Use_Snippets then
         return Item;
      end if;

      --  Check if we are dealing with a subprogram and return a completion
      --  snippet that lists all the formal parameters if it's the case.

      Subp_Spec_Node := Name.P_Basic_Decl.P_Subp_Spec_Or_Null;

      if Subp_Spec_Node.Is_Null then
         return Item;
      end if;

      declare
         Insert_Text : VSS.Strings.Virtual_String := Label;
         All_Params  : constant Libadalang.Analysis.Param_Spec_Array :=
           Subp_Spec_Node.P_Params;

         Params : constant Libadalang.Analysis.Param_Spec_Array :=
           (if Is_Dot_Call
            then All_Params (All_Params'First + 1 .. All_Params'Last)
            else All_Params);
         --  Remove the first formal parameter from the list when the dotted
         --  notation is used.

         Idx                : Positive := 1;
         Nb_Params          : Natural := 0;
         Use_Named_Notation : Boolean := False;
      begin

         --  Create a completion snippet if the subprogram expects some
         --  parameters.

         if Params'Length /= 0 then
            Item.insertTextFormat :=
              (Is_Set => True,
               Value  => LSP.Enumerations.Snippet);

            Insert_Text.Append (" (");

            --  Compute number of params to know if named notation should be
            --  used.

            for Param of Params loop
               Nb_Params := Nb_Params + Param.F_Ids.Children_Count;
            end loop;

            Use_Named_Notation :=
              Named_Notation_Threshold > 0
              and then Nb_Params >= Named_Notation_Threshold;

            for Param of Params loop
               for Id of Param.F_Ids loop
                  declare
                     Mode      : constant Langkit_Support.Text.Text_Type :=
                       Param.F_Mode.Text;
                     Mode_Text : constant Langkit_Support.Text.Text_Type :=
                       (if Mode /= "" then Mode & " " else "");

                     Named_Template      :
                       constant VSS
                                  .Strings
                                  .Templates
                                  .Virtual_String_Template :=
                         "{} => ${{{}:{}{}}, ";
                     Positional_Template :
                       constant VSS
                                  .Strings
                                  .Templates
                                  .Virtual_String_Template :=
                         "${{{}:{} : {}{}}, ";
                     Text                : VSS.Strings.Virtual_String;

                  begin
                     if Use_Named_Notation then
                        Text :=
                          Named_Template.Format
                            (LSP.Formatters.Texts.Image (Id.Text),
                             VSS.Strings.Formatters.Integers.Image (Idx),
                             LSP.Formatters.Texts.Image (Mode_Text),
                             LSP.Formatters.Texts.Image
                               (Param.F_Type_Expr.Text));

                     else
                        Text :=
                          Positional_Template.Format
                            (VSS.Strings.Formatters.Integers.Image (Idx),
                             LSP.Formatters.Texts.Image (Id.Text),
                             LSP.Formatters.Texts.Image (Mode_Text),
                             LSP.Formatters.Texts.Image
                               (Param.F_Type_Expr.Text));
                     end if;

                     Insert_Text.Append (Text);
                     Idx := Idx + 1;
                  end;
               end loop;
            end loop;

            --  Remove the ", " substring that has been appended in the last
            --  loop iteration.

            declare
               First   :
                 constant VSS.Strings.Character_Iterators.Character_Iterator :=
                   Insert_Text.At_First_Character;
               Last    : VSS.Strings.Character_Iterators.Character_Iterator :=
                 Insert_Text.At_Last_Character;
               Success : Boolean
               with Unreferenced;

            begin
               Success := Last.Backward;
               Success := Last.Backward;

               Insert_Text := Insert_Text.Slice (First, Last);
               --  ??? May be replaced by "Head" like procedure when it will be
               --  implemented.
            end;

            --  Insert '$0' (i.e: the final tab stop) at the end.
            Insert_Text.Append (")$0");

            Item.insertText := Insert_Text;
         end if;
      end;

      return Item;
   end Compute_Completion_Item;

   function Create_Auto_Import_Command
     (Context : LSP.Ada_Contexts.Context;
      Node    : Libadalang.Analysis.Ada_Node;
      Name    : Libadalang.Analysis.Defining_Name;
      Where   : LSP.Structures.TextDocumentPositionParams)
      return LSP.Structures.Command_Optional
   is

      procedure Get_Missing_Unit_And_Qualifier
        (Missing_Unit_Name : out VSS.Strings.Virtual_String;
         Missing_Qualifier : out VSS.Strings.Virtual_String);
      --  Get the missing unit name and qualifier (if needed) for invisible
      --  completion items.

      ------------------------------------
      -- Get_Missing_unit_and_qualifier --
      ------------------------------------

      procedure Get_Missing_Unit_And_Qualifier
        (Missing_Unit_Name : out VSS.Strings.Virtual_String;
         Missing_Qualifier : out VSS.Strings.Virtual_String)
      is
         use Libadalang.Analysis;

         Unit_Full_Qual_Name : constant VSS.Strings.Virtual_String :=
           VSS.Strings.To_Virtual_String
             (Name.P_Enclosing_Compilation_Unit.P_Decl.P_Fully_Qualified_Name);
         --  The fully qualified name of the completion item symbol's unit.

         Dotted_Node : constant Ada_Node :=
           (if Node.Kind in Libadalang.Common.Ada_Dotted_Name_Range
            then Node
            else Node.Parent);

         Is_Dotted_Name : constant Boolean :=
           not Dotted_Node.Is_Null
           and then
             Dotted_Node.Kind in Libadalang.Common.Ada_Dotted_Name_Range;
         --  Check if we are completing a dotted name. We want to prepend the
         --  right qualifier only if it's not the case.

         Dotted_Node_Prefix : constant VSS.Strings.Virtual_String :=
           (if Is_Dotted_Name
            then
              VSS.Strings.To_Virtual_String
                (Dotted_Node.As_Dotted_Name.F_Prefix.Text)
            else VSS.Strings.Empty_Virtual_String);
         --  The prefix of the dotted name we are completing, or an empty
         --  string if we are not completing a dotted name.

         Missing_Unit_Root_Decl : constant Libadalang.Analysis.Basic_Decl :=
           Name.P_Enclosing_Compilation_Unit.P_Decl;
         --  The missing unit root declaration for this invisible symbol (e.g:
         --  the "Ada.Text_IO" package declaration for the
         --  "Ada.Text_IO.Put_Line" subprogram).

      begin
         Missing_Unit_Name := Unit_Full_Qual_Name;

         --  We are completing a dotted name but its prefix does not match
         --  with the completion item's defining name's unit: this means we
         --  are dealing with either renames (e.g: 'GNAT.Strings.Strings_Access'
         --  is a forward declaration of 'System.Strings.String_Access') or
         --  partially qualified dotted completion (e.g: the user typed
         --  'Child.' to reference a 'Parent.Child.' package).
         --  If the prefix corresponds to a known LAL unit (will be the case for
         --  renames), import the unit corresponding to the prefix instead.
         --  We don't want to this for partially qualified names: we still want
         --  to import the fully qualified unit (so import 'Parent.Child' even
         --  if the user just type 'Child.')
         if Is_Dotted_Name
           and then not Missing_Unit_Name.Starts_With (Dotted_Node_Prefix)
           and then
             not Get_From_Provider
                   (Context => Context.LAL_Context,
                    Name    =>
                      VSS.Strings.Conversions.To_Wide_Wide_String
                        (Dotted_Node_Prefix),
                    Kind    => Libadalang.Common.Unit_Specification)
                   .Root
                   .Is_Null
         then
            Missing_Unit_Name := Dotted_Node_Prefix;
         end if;

         --  We should not add any qualifier if the user accepted the
         --  completion item corresponding to the missing unit itself (e.g: if
         --  the user selects "Ada.Text_IO" in the completion window, we do not
         --  need to add any qualifier) or if he's completing a dotted name.
         Missing_Qualifier :=
           (if Is_Dotted_Name
              or else Name.P_Basic_Decl = Missing_Unit_Root_Decl
            then VSS.Strings.Empty_Virtual_String
            else Missing_Unit_Name);
      end Get_Missing_Unit_And_Qualifier;

      use LSP.Ada_Handlers.Refactor;

      Auto_Import_Command : Auto_Import.Command;
      --  The auto-import command.

      Missing_Unit_Name : VSS.Strings.Virtual_String;
      Missing_Qualifier : VSS.Strings.Virtual_String;
   begin
      Get_Missing_Unit_And_Qualifier (Missing_Unit_Name, Missing_Qualifier);

      Auto_Import_Command.Initialize
        (Context     => Context,
         Where       => Where,
         With_Clause => Missing_Unit_Name,
         Prefix      => Missing_Qualifier);

      return
        (Is_Set => True,
         Value  =>
           (title     => <>,
            command   =>
              VSS.Strings.Conversions.To_Virtual_String
                (Auto_Import.Command'External_Tag),
            arguments => Auto_Import_Command.Write_Command_Args));
   end Create_Auto_Import_Command;

   ------------------
   -- Is_End_Token --
   ------------------

   function Is_End_Token
     (Token : Libadalang.Common.Token_Reference) return Boolean
   is
      use Libadalang.Common;
   begin
      if Token = No_Token then
         return False;
      end if;

      declare
         End_Token : constant Libadalang.Common.Token_Data_Type :=
           Libadalang.Common.Data (Token);

         Token_Kind : constant Libadalang.Common.Token_Kind :=
           Libadalang.Common.Kind (End_Token);
      begin
         return Token_Kind = Libadalang.Common.Ada_End;
      end;
   end Is_End_Token;

   ------------------------
   -- Is_Full_Sloc_Equal --
   ------------------------

   function Is_Full_Sloc_Equal
     (Left, Right : Libadalang.Analysis.Defining_Name) return Boolean
   is
      use type Libadalang.Analysis.Analysis_Unit;
      use type Langkit_Support.Slocs.Source_Location_Range;
   begin
      return
        Left.Sloc_Range = Right.Sloc_Range and then Left.Unit = Right.Unit;
   end Is_Full_Sloc_Equal;

   ---------------------------------------
   -- Set_Completion_Item_Documentation --
   ---------------------------------------

   procedure Set_Completion_Item_Documentation
     (Handler                 : in out LSP.Ada_Handlers.Message_Handler;
      Context                 : in out LSP.Ada_Contexts.Context;
      Name                    : Libadalang.Analysis.Defining_Name;
      Item                    : in out LSP.Structures.CompletionItem;
      Compute_Doc_And_Details : Boolean) is
   begin
      --  Compute the 'documentation' and 'detail' fields immediately if
      --  requested (i.e: when the client does not support lazy computation
      --  for these fields or if we are dealing with predefined types).
      if Compute_Doc_And_Details or else LSP.Utils.Is_Synthetic (Name) then
         declare
            Qual_Text            : VSS.Strings.Virtual_String;
            Decl_Text            : VSS.Strings.Virtual_String;
            Loc_Text             : VSS.Strings.Virtual_String;
            Doc_Text             : VSS.Strings.Virtual_String;
            Aspects_Text         : VSS.Strings.Virtual_String;
            Fully_Qualified_Name : constant VSS.Strings.Virtual_String :=
              VSS.Strings.To_Virtual_String (Name.P_Fully_Qualified_Name);
         begin
            LSP.Ada_Documentation.Get_Tooltip_Text
              (Name               => Name,
               Origin             => Libadalang.Analysis.No_Ada_Node,
               Style              => Context.Get_Documentation_Style,
               Declaration_Text   => Decl_Text,
               Qualifier_Text     => Qual_Text,
               Location_Text      => Loc_Text,
               Documentation_Text => Doc_Text,
               Aspects_Text       => Aspects_Text);

            Item.detail :=
              Fully_Qualified_Name
              & VSS.Characters.Latin.Line_Feed
              & VSS.Characters.Latin.Line_Feed
              & Decl_Text;

            if not Doc_Text.Is_Empty then
               Loc_Text.Append (2 * VSS.Characters.Latin.Line_Feed);
               Loc_Text.Append (Doc_Text);
            end if;

            Item.documentation :=
              (Is_Set => True,
               Value  =>
                 LSP.Utils.To_Documentation
                   (Loc_Text, Handler.Client.Completion_Doc_Kind));
         end;

      else
         --  Set node's location to the 'data' field of the completion item, so
         --  that we can retrieve it in the completionItem/resolve handler.
         LSP.Structures.LSPAny_Vectors.To_Any
           (Context.To_LSP_Location
              (Name.Unit.Get_Filename, Handler.To_LSP_Range (Name)),
            Item.data);
      end if;
   end Set_Completion_Item_Documentation;

   -----------------------
   -- Skip_Dotted_Names --
   -----------------------

   function Skip_Dotted_Names
     (Node : Libadalang.Analysis.Ada_Node) return Libadalang.Analysis.Ada_Node
   is
      use Libadalang.Common;
      Parent : Libadalang.Analysis.Ada_Node := Node;
   begin
      while not Parent.Is_Null
        and then Parent.Kind = Libadalang.Common.Ada_Dotted_Name
      loop
         Parent := Parent.Parent;
      end loop;

      return Parent;
   end Skip_Dotted_Names;

   -----------------------
   -- Write_Completions --
   -----------------------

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
      Result                    : in out LSP.Structures.CompletionItem_Vector)
   is
      use all type Libadalang.Common.Ada_Node_Kind_Type;

      use type Libadalang.Common.Token_Kind;
      use type Libadalang.Common.Token_Reference;

      Use_Auto_Import_Command : constant Boolean :=
        Handler.Get_Configuration.Insert_With_Clauses
        and then not Node.Is_Null
        and then
          not (for some Parent of Node.Parents =>
                 Parent.Kind = Ada_With_Clause);

      function Start_Sloc
        (Token : Libadalang.Common.Token_Reference)
         return Langkit_Support.Slocs.Source_Location
      is (Langkit_Support.Slocs.Start_Sloc
            (Libadalang.Common.Sloc_Range (Libadalang.Common.Data (Token))));

      function Auto_Import_Command
        (Name    : Libadalang.Analysis.Defining_Name;
         Visible : Boolean) return LSP.Structures.Command_Optional
      is (if Visible or not Use_Auto_Import_Command
          then (Is_Set => False)
          else
            Create_Auto_Import_Command
              (Context,
               Node,
               Name,
               Where => Document.To_LSP_Position (Start_Sloc (Token))));
      --  If the corresponding setting is enabled, and if we are not completing
      --  within a with-clause, create a command to insert the missing
      --  with-clause/qualifier.

      package String_Sets is new Ada.Containers.Hashed_Sets
        (VSS.Strings.Virtual_String,
         VSS.Strings.Hash,
         VSS.Strings."=",
         VSS.Strings."=");

      Seen : String_Sets.Set;
      --  Set of found visible names in canonical form
   begin

      --  Write Result in two pases. Firstly append all visible names and
      --  populate Seen set. Then append invisible names not in Seen.

      for Visible in reverse Boolean loop
         --  Phase: True then False
         for Cursor in Names.Iterate loop
            declare
               Append    : Boolean := False;
               Info      : constant Name_Information := Names (Cursor);
               Name      : constant Libadalang.Analysis.Defining_Name :=
                 Completion_Maps.Key (Cursor);
               Selector  : constant Libadalang.Analysis.Name :=
                 Name.P_Relative_Name;
               Label     : VSS.Strings.Virtual_String;
               Canonical : VSS.Strings.Virtual_String;
            begin
               if Visible and Info.Is_Visible then
                  Label := VSS.Strings.To_Virtual_String (Selector.Text);
                  Canonical := LSP.Utils.Canonicalize (Label);
                  Seen.Include (Canonical);
                  Append := True;
               elsif not Visible and not Info.Is_Visible then
                  --  Append invisible name on if no such visible name found
                  Label := VSS.Strings.To_Virtual_String (Selector.Text);
                  Canonical := LSP.Utils.Canonicalize (Label);
                  Append := not Seen.Contains (Canonical);
               end if;

               if Append then
                  declare
                     Item : LSP.Structures.CompletionItem :=
                       Compute_Completion_Item
                         (Handler                   => Handler,
                          Context                   => Context,
                          Name                      => Name,
                          Label                     => Label,
                          Command                   =>
                            Auto_Import_Command (Name, Info.Is_Visible),
                          Use_Snippets              => Info.Use_Snippets,
                          Has_Label_Details_Support =>
                            Has_Label_Details_Support,
                          Compute_Doc_And_Details   => Compute_Doc_And_Details,
                          Named_Notation_Threshold  =>
                            Named_Notation_Threshold,
                          Is_Dot_Call               => Info.Is_Dot_Call,
                          Is_Visible                => Info.Is_Visible,
                          Pos                       => Info.Pos,
                          Weight                    => Info.Weight);

                     --  Destination range for pretty printed snippet's
                     --  textEdit:  replace the typed name with the formatted
                     --  snippet, or insert at the cursor after a dot or
                     --  whitespace.
                     --  Its start column also determines the snippet's
                     --  indentation.
                     Span : constant LSP.Structures.A_Range :=
                       (if Token /= Libadalang.Common.No_Token
                          and then not Libadalang.Common.Is_Trivia (Token)
                          and then
                            Libadalang.Common.Kind
                              (Libadalang.Common.Data (Token))
                            /= Libadalang.Common.Ada_Dot
                        then
                          Document.To_A_Range
                            (Libadalang.Common.Sloc_Range
                               (Libadalang.Common.Data (Token)))
                        else
                          (start  => Position,
                           an_end => Position));
                  begin
                     --  Pretty print the snippet to be inserted in the document
                     Pretty_Print_Snippet
                       (Context  => Context,
                        Document => Document,
                        Prefix   => "",  --  The snippet includes the callee.
                        Offset   =>
                          Natural
                            (Document.To_Source_Location (Span.start).Column)
                          - 1,
                        Span     => Span,
                        Result   => Item);
                     Result.Append (Item);
                  end;
               end if;
            end;
         end loop;
      end loop;
   end Write_Completions;

   --------------------------
   -- Pretty_Print_Snippet --
   --------------------------

   procedure Pretty_Print_Snippet
     (Context  : LSP.Ada_Contexts.Context;
      Document : LSP.Ada_Documents.Document;
      Prefix   : VSS.Strings.Virtual_String;
      Offset   : Natural;
      Span     : LSP.Structures.A_Range;
      Result   : in out LSP.Structures.CompletionItem)
   is
      use type LSP.Enumerations.InsertTextFormat;
      Formatted : VSS.Strings.Virtual_String;
      Success   : Boolean;
   begin
      if not LSP.Ada_Configurations.Completion_Formatting
        or else Result.insertText.Is_Empty
        or else not Result.insertTextFormat.Is_Set
        or else Result.insertTextFormat.Value /= LSP.Enumerations.Snippet
      then
         return;
      end if;

      LSP.Ada_Handlers.Formatting.Format_Snippet
        (Context   => Context,
         URI       => Document.URI,
         Text      => Prefix & Result.insertText,
         Offset    => Offset,
         Formatted => Formatted,
         Success   => Success);

      if not Success then
         return;
      end if;

      --  The text is already formatted, don't try to indent it.
      Result.insertTextMode := (True, LSP.Enumerations.asIs);

      --  A parameter completion's label is too verbose for client filtering.
      --  Name completions already have a suitable label.
      if not Prefix.Is_Empty then
         Result.filterText := Prefix;
      end if;

      Result.textEdit :=
        (True,
         (True,
          (a_range => Span,
           newText => Formatted)));
   end Pretty_Print_Snippet;

end LSP.Ada_Completions;
