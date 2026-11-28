{
  val b = 0;
  var a = 0;
  var x = 0;
  a = 2;
  (10 / a) + {
    val useless = 5;
    10 + 1;
    useless + 1 - b;
    x = 10;
    0
  };
  x
}

/*
Before dependencies are added, it gives:
{
  var a = 0;
  var x = 0;
  ((10 / a) + {
    x = 10;
    0
  });
  x
}
We need to restore dependencies from SDG to include 'a = 2;'
*/

/*
After dependencies are added, we get:
{
  var a = 0;
  var x = 0;
  a = 2;
  ((10 / a) + {
    x = 10;
    0
  });
  x
}
*/