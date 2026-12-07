package plscala.skunktests

object Env:
  def get(name: String): Option[String] = sys.env.get(name)
