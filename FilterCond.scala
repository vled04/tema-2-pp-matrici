import scala.language.implicitConversions

trait FilterCond {
  def eval(r: Row): Option[Boolean]

  // TODO 2.2
  def ===(other: FilterCond): FilterCond = Compound(_ == _, List(this, other))

  def &&(other: FilterCond): FilterCond = Compound(_ && _, List(this, other))

  def ||(other: FilterCond): FilterCond = Compound(_ || _, List(this, other))

  def unary_! : FilterCond = Not(this)
}

case class Field(colName: String, predicate: String => Boolean) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    r.get(colName).map(predicate)
  }
}

case class Compound(op: (Boolean, Boolean) => Boolean, conditions: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    if (op(false, true) == true) {
      Some(conditions.map(_.eval(r)).flatten.foldLeft(false)(op))
    } else {
      Some(conditions.map(_.eval(r)).flatten.foldLeft(true)(op))
    }
  }
}

case class Not(f: FilterCond) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    f.eval(r).map(b => !b)
  }
}

def And(f1: FilterCond, f2: FilterCond): FilterCond = {
  f1 && f2
}
def Or(f1: FilterCond, f2: FilterCond): FilterCond = {
  f1 || f2
}
def Equal(f1: FilterCond, f2: FilterCond): FilterCond = {
  f1 === f2
}

case class Any(fs: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    if (fs.map(_.eval(r)).contains(Some(true))) {
      Some(true)
    } else {
      Some(false)
    }
  }
}

case class All(fs: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    if (fs.map(_.eval(r)).contains(Some(false))) {
      Some(false)
    } else {
      Some(true)
    }
  }
}