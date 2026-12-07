package plscala.skunktests

import scala.scalajs.js

/** Environment variables of the Node.js process. */
object Env:
  def get(name: String): Option[String] =
    val value = js.Dynamic.global.process.env.selectDynamic(name)
    if js.isUndefined(value) then None else Some(value.asInstanceOf[String])
