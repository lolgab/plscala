package plscala.tests.generated

/** Used by the generated classes through `--type products.id=ProductId`. */
opaque type ProductId = Long

object ProductId:
  def apply(id: Long): ProductId = id
  extension (id: ProductId) inline def value: Long = id
  given Ordering[ProductId] = Ordering.Long
