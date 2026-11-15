{
  val x = 10;
  val y =
      { val h = 7;
        val a = 10;
        a + 5 } -
      { var z = 5;
        z = z + x;
        z };
  y
}

{
  val x = 10;
  val h = 7;
  val a = 10;
  temp = a + 5;
  var z = 5;
  z = z + x;
  val y = temp - z
  y
}