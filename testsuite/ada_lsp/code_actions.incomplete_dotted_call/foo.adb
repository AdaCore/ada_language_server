procedure Foo is
   package Types is type Num is new Integer; end Types;
   procedure Outer (A : Integer; B : Integer) is null;
begin
   Outer (123, Types.(2));
   Outer (123, Types .);
end Foo;
