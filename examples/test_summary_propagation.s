{
  def first(a: Int, b: Int): Int = a;
  def wrapper(x: Int, y: Int): Int = first(y, x);
  wrapper(10, 20)
}