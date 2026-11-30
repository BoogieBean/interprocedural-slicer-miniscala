{
  // Process a batch of shop orders. Amounts are integer currency units.
  val orderCount = 18;
  val taxRate = 25;
  val packingCost = 7;
  var orderId = 1;
  var totalRevenue = 0;
  var totalPostage = 0;
  var totalPoints = 0;
  var heavyParcels = 0;
  var auditChecksum = 0;

  def unitPrice(category: Int): Int = {
    if (category == 0) 120
    else if (category == 1) 85
    else 240
  };

  def discountedTotal(price: Int, quantity: Int, member: Boolean): Int = {
    val gross = price * quantity;
    val bulkDiscount = if (5 <= quantity) gross * 10 / 100 else 0;
    val memberDiscount = if (member) (gross - bulkDiscount) * 5 / 100 else 0;
    gross - bulkDiscount - memberDiscount
  };

  def zoneSurcharge(zone: Int): Int = {
    if (zone == 0) 0
    else if (zone == 1) 15
    else 35
  };

  def shippingCharge(amount: Int, zone: Int, weight: Int, packing: Int): Int = {
    val baseCharge = if (500 <= amount) 0 else 30;
    val weightCharge = if (2000 < weight) 20 else 0;
    baseCharge + zoneSurcharge(zone) + weightCharge + packing
  };

  def invoiceTotal(amount: Int, postage: Int, rate: Int): Int = {
    // The value of this block contributes to the surrounding expression.
    amount + {
      val tax = amount * rate / 100;
      tax
    } + postage
  };

  def rewardPoints(amount: Int, member: Boolean): Int = {
    val basePoints = amount / 20;
    val multiplier = if (member) 2 else 1;
    basePoints * multiplier
  };

  def auditCode(id: Int, category: Int, quantity: Int): Int = {
    val productCode = category * 100 + quantity;
    (id * 31 + productCode) % 997
  };

  // Generate repeatable sample orders in place of reading an input file.
  while (orderId <= orderCount) {
    val category = orderId % 3;
    val quantity = 1 + orderId % 6;
    val zone = (orderId / 3) % 3;
    val member = orderId % 2 == 0;
    val weight = quantity * 450;
    val netAmount = discountedTotal(unitPrice(category), quantity, member);
    val postage = shippingCharge(netAmount, zone, weight, packingCost);
    val invoice = invoiceTotal(netAmount, postage, taxRate);
    val points = rewardPoints(netAmount, member);
    val code = auditCode(orderId, category, quantity);

    totalRevenue = totalRevenue + invoice;
    totalPostage = totalPostage + postage;
    totalPoints = totalPoints + points;
    auditChecksum = (auditChecksum + code) % 997;
    if (2000 < weight) {
      heavyParcels = heavyParcels + 1
    } else ();
    orderId = orderId + 1
  };

  // Select a different final expression to explore another backward slice:
  // totalRevenue, totalPostage, totalPoints, heavyParcels, or auditChecksum.
  heavyParcels
}
