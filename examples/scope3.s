{
  val a = 5;
  var x = 0;
  var useless = 0;
  def f() = {
    1
  };
  def func(a, b) = {
     useless = 1;
     x = x + a - b;
     x
  };
  if(x == 1) useless = 5
  else useless = 10;
  x = func(a, 2);
  x
}

/*
{ 
  val a = 5; 
  var x = 0; 
  def func(a,b) = { 
    x = ((x + a) - b); 
    x 
  }; 
  x = func(a,2); 
  x 
}
*/