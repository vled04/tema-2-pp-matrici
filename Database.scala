case class Database(tables: List[Table]) {
  // TODO 3.0
  override def toString: String = ???

  // TODO 3.1
  def insert(tableName: String): Database = {
    if (tables.filter(table => table.tableName == tableName) != Nil) {
      Database(tables)
    } else {
      val allTables = tables :+ Table(tableName, Nil)
      Database(allTables)
    }
  }

  // TODO 3.2
  def update(tableName: String, newTable: Table): Database = {
    if (tables.filter(table => table.tableName == tableName) != Nil) {
      val newTables = tables.map { table =>
        if (table.tableName == tableName) {
          newTable
        } else {
          table
        }
      }
      Database(newTables)
    } else {
      Database(tables)
    }
  }

  // TODO 3.3
  def delete(tableName: String): Database = {
    Database(tables.filterNot(table => table.tableName == tableName))
  }

  // TODO 3.4
  def selectTables(tableNames: List[String]): Option[Database] = {
    val check = tableNames.filter { name =>
      if (tables.filter(table => table.tableName == name) != Nil) {
        true
      } else {
        false
      }
    }
    if (check.contains("false")) {
      None
    } else {
      val newTables = tables.filter { table => tableNames.contains(table.tableName) }
      Some(Database(newTables))
    }
  }

  // TODO 3.5
  // Implement indexing here
  def apply(index: Int): Table = {
    tables(index)
  }
}
