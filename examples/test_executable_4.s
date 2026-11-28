{
  val a = 4;
  var x = 0;
  var y = 3;
  var useless = 0;
  def fun1(a) = {
    useless + 1;
    x = x + 1;
    a + x
  };
  y + fun1(y)
}

/*
{
  var x = 0;
  var y = 3;
  def fun1(a) = {
    x = (x + 1);
    (a + x)
  };
  (y + fun1(y))
}
*/