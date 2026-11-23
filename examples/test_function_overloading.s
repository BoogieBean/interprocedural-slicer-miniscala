{
  val a = 1;
  val b = 2;
  def myFun(x) = {
    x + 1
  };
  def myFun(x, y) = { // this overwrites the other definition
    x + y
  };
  myFun(a) + myFun(a, b)
}