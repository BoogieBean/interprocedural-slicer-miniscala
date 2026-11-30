{
  val x = 10;
  val y = 20;
  var z = 0;
  var useless = 0;

  if (x < 20)
    { z = z + x;
      if (z < 10) z = z + 1
      else z
    }
  else
    {useless = y};
  z
}

/*
{
  val x = 10;
  var z = 0;
  if ((x < 20)) {
    z = (z + x);
    if ((z < 10)) z = (z + 1)
    else {  }
  }
  else {  };
  z
}
*/

/*
{
  val x = 10;
  val y = 20;
  var z = 0;
  var useless = 0;
  if ((x < 20)) {
    z = (z + x);
    if ((z < 10)) z = (z + 1)
    else z;
    () }
  else
    useless = y;
  z }

{
  val x = 10;
  val y = 20;
  var z = 0;
  var useless = 0;
  (if ((x < 20)) {
    z = (z + x);
    (if ((z < 10)) z = (z + 1)
    else z)
  }
  else
    useless = y);
  z
}
*/