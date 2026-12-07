package plscala

/** The PostgreSQL scalar types plscala knows how to send, receive and generate.
  *
  * Every Scala value that reaches the database is converted to one of these kinds. The JVM representation of each kind
  * is fixed and documented on each case; integrations rely on it.
  */
enum ScalarKind(val sqlName: String, val formatTypeName: String):
  /** `Short` */
  case Int2 extends ScalarKind("int2", "smallint")

  /** `Int` */
  case Int4 extends ScalarKind("int4", "integer")

  /** `Long` */
  case Int8 extends ScalarKind("int8", "bigint")

  /** `Float` */
  case Float4 extends ScalarKind("float4", "real")

  /** `Double` */
  case Float8 extends ScalarKind("float8", "double precision")

  /** `scala.math.BigDecimal` */
  case Numeric extends ScalarKind("numeric", "numeric")

  /** `Boolean` */
  case Bool extends ScalarKind("bool", "boolean")

  /** `String` */
  case Text extends ScalarKind("text", "text")

  /** `java.util.UUID` */
  case Uuid extends ScalarKind("uuid", "uuid")

  /** `java.time.LocalDate` */
  case Date extends ScalarKind("date", "date")

  /** `java.time.LocalTime` */
  case Time extends ScalarKind("time", "time without time zone")

  /** `java.time.LocalDateTime` */
  case Timestamp extends ScalarKind("timestamp", "timestamp without time zone")

  /** `java.time.OffsetDateTime` */
  case Timestamptz extends ScalarKind("timestamptz", "timestamp with time zone")

  /** `Array[Byte]` */
  case Bytea extends ScalarKind("bytea", "bytea")
