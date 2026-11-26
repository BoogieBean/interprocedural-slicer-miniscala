{
  val s = 10;
  val useless = 7;
  val useful = 10;
  var x = {
    val y = 50;
    val useless2 = 1000;
    y - useful
  };
  x + 100 / s
}

/*
Slice result: 
{
  val s = 10;
  val useful = 10;
  var x = {
    val y = 50;
    y - useful
  };
  x + (100 / s)
}
*/