{
  val a = 5;
  var x = 0;
  def func1(a, b) = {
     var y = 0;
     def innerFunc1(x) = {
       y + x
     };
     innerFunc1(a);
     x = x + a - b;
     x
  };
  def func2(a) = {
       a + 1
   };
  x = func1(a, 2);
  x
}

/*
{ 
  val a = 5; 
  var x = 0; 
  def func1(a,b) = { 
    x = ((x + a) - b); 
    x 
  }; 
  x = func1(a,2); 
  x 
}
*/