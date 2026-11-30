// Slice of order_processing.s on heavyParcels
{
  val orderCount = 18;
  var orderId = 1;
  var heavyParcels = 0;
  while ((orderId <= orderCount)) {
    val quantity = (1 + (orderId % 6));
    val weight = (quantity * 450);
    if ((2000 < weight)) {
      heavyParcels = (heavyParcels + 1)
    } else ();
    orderId = (orderId + 1)
  };
  heavyParcels
}