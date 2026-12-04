{
  var x = 1;
  var y = {
    if (x < 2) 5 // doesn't pass the type-checker
    else x = 2
  };
  y
}