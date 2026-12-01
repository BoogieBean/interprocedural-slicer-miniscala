{
  val orderCount = 18;
  var orderId = 1;
  var totalPoints = 0;
  def unitPrice(category: Int): Int = {
    if ((category == 0)) 120
    else
      if ((category == 1)) 85
      else 240
  };
  def discountedTotal(price: Int,quantity: Int,member: Boolean): Int = {
    val gross = (price * quantity);
    val bulkDiscount =
      if ((5 <= quantity)) ((gross * 10) / 100)
      else 0;
    val memberDiscount =
      if (member) (((gross - bulkDiscount) * 5) / 100)
      else 0; ((gross - bulkDiscount) - memberDiscount)
  };
  def rewardPoints(amount: Int,member: Boolean): Int = {
    val basePoints = (amount / 20);
    val multiplier = if (member) 2 else 1;
    (basePoints * multiplier)
  };
  while ((orderId <= orderCount)) {
    val category = (orderId % 3);
    val quantity = (1 + (orderId % 6));
    val member = ((orderId % 2) == 0);
    val netAmount = discountedTotal(unitPrice(category),quantity,member);
    val points = rewardPoints(netAmount,member);
    totalPoints = (totalPoints + points);
    orderId = (orderId + 1)
  };
  totalPoints
}