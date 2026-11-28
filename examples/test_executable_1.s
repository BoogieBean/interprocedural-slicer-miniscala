{
  val y = 0;
  var x = 0;
  x = {
    val useless = 42;
    val z = 0;
    { x + 10 - z }
  };
  x
}

/*
{ 
  var x = 0; 
  x = { 
    val z = 0; 
    { ((x + 10) - z) } 
  }; 
  x 
}
*/