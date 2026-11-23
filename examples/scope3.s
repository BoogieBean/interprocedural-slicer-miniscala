{
  val a = 5;
  var x = 0;
  def func(a) = {
     x = x + a;
     x
  };
  x = func(a);
  x
}