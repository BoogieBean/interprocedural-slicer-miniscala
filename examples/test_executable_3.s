{
  val a = 100;
  var x = 0;
  {
    val unused = {
      x = 10;
      a
    };
    ()
  };
  x
}

/*
{
  val a = 100;
  var x = 0;
  {
    val unused = {
      x = 10;
      a
    }
  };
  x
}

More accurate would be:
{
  var x = 0;
  {
    val unused = {
      x = 10;
    }
  };
  x
}
Because 'val unused' is never used, so the result of the rhs expression is irrelevant.
*/