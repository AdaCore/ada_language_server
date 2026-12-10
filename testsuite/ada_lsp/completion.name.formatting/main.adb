procedure Main is
   package Ops is
      procedure Long_Name
        (First_Long_Parameter   : Integer;
         Second_Long_Parameter  : out Integer;
         Third_Long_Parameter   : in out Integer;
         Fourth_Long_Parameter  : Integer;
         Fifth_Long_Parameter   : Integer;
         Sixth_Long_Parameter   : Integer;
         Seventh_Long_Parameter : Integer;
         Eighth_Long_Parameter  : Integer) is null;
   end Ops;
   use Ops;

   procedure Foobar_1
     (A : Integer; B : out Integer; C : in out Integer;
      D, E, F, G, H : Integer) is null;
begin
   Ops.Long_N;
   Long_N;
   Foob;
end Main;
