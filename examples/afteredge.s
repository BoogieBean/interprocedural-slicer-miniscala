{
  var x = 0;
  def one() = {x = x + 1; 1};
  x = 2;
  x + one()
}