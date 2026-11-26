{
  val y = 1;
  var x = 0;
  def func(x) = {
     x = x + 1; //doesn't work because x is param
     x
  };
  func(y)
}