{
  val a = 5;
  var x = 0;
  def func(a, b) = {
     x = x + a - b;
     x
  };
  x = func(a, 2);
  x
}