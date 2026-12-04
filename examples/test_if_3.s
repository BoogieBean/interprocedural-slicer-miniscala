{
  var x = 0;

  if (true)
    ({ x = 10; 5 } + 1)
  else
    99;

  x
}

/*
{
  var x = 0;
  if (true) {
    ({ x = 10; 5 } + 1);
    ()
  }
  else
    {  };
  x
}
*/