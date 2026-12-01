procedure Main is
   package Operations is
      type Receiver is tagged null record;
      procedure Run (Self : Receiver; Value : Integer) is null;
   end Operations;
   use Operations;

   package Foo is
      package Bar is
         procedure Hello_World (Value : Integer) is null;
      end Bar;
   end Foo;

   Obj : Receiver;
begin
   Obj.
   --  The parser joins this call to the incomplete dotted name above.
   Obj.Run (1);

   Foo
      .Bar
         .Hello_;

   Foo
      .Bar
         .Hello_
           (42);
end Main;
