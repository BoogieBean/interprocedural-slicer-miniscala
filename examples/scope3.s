{
  var x = 0;
  def func() = {
     x = x + 1;
     x
  };
  x = func();
  x
}