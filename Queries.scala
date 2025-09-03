object Queries {
  def query_1(db: Database, ageLimit: Int, cities: List[String]): Option[Table] = {
    Some(db.tables.find(table => table.tableName == "Customers").get
      .filter(Field("age", _.toInt >= ageLimit) && Field("city", cities.contains)).sort("id"))
  }

  def query_2(db: Database, date: String, employeeID: Int): Option[Table] = {
     Some(db.tables.find(table => table.tableName == "Orders").get
     .filter(Field("date", _.replace("-", "").toInt > date.replace("-", "").toInt)
            && Field("employee_id", _.toInt != employeeID)).select(List("cost", "order_id"))
     .sort("cost", false))
  }

  def query_3(db: Database, minCost: Int): Option[Table] = {
      Some(db.tables.find(table => table.tableName == "Orders").get
      .filter(Field("cost", _.toInt >= minCost)).select(List("order_id","employee_id","cost"))
      .sort("employee_id"))
  }
}

