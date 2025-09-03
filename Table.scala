
type Row = Map[String, String]
type Tabular = List[Row]

case class Table(tableName: String, tableData: Tabular) {

  // TODO 1.0
  def header: List[String] = tableData.head.keys.toList

  def data: Tabular = tableData

  def name: String = tableName


  // TODO 1.1
  override def toString: String = {
    val header = tableData.head.keys.mkString(",")
    val rows = tableData.map(_.values.mkString(",")).mkString("\n")
    s"$header\n$rows"
  }

  // TODO 1.3
  def insert(row: Row): Table = {
    val id = row.head._2
    val exists = this.tableData.exists(e => e.values.exists(_ == id))
    if (!exists) {
      Table(tableName, tableData :+ row)
    } else {
      val newTableData = this.tableData.updated(id.toInt - 1, row)
      Table(tableName, newTableData)
    }
  }


  // TODO 1.4
  def delete(row: Row): Table = {
    tableData.find(myRow => myRow == row) match {
      case Some(_) => Table(tableName, tableData.filter(_ != row))
      case None => Table(tableName, tableData)
    }
  }

  // TODO 1.5
  def sort(column: String, ascending: Boolean = true): Table = {
    val newData = tableData.sortBy(x => x(column))
    if (ascending) {
      Table(tableName, newData)
    } else {
      Table(tableName, newData.reverse)
    }
  }

  // TODO 1.6
  def select(columns: List[String]): Table = {
    val newData = tableData.map {
      map => map.filter({ case (key, _) => columns.contains(key) })
    }
    Table(tableName, newData)
  }

  // TODO 1.7
  def cartesianProduct(otherTable: Table): Table = {
    val newTableDataThis = this.tableData.map({ map =>
      map.map {
        case (key, value) => (this.tableName.concat(".").concat(key), value)
      }
    })
    val newTableDataOther = otherTable.tableData.map({ map =>
      map.map {
        case (key, value) => (otherTable.tableName.concat(".").concat(key), value)
      }
    })
    val newTableDataFinal = newTableDataThis.map { row =>
      newTableDataOther.map {
        row2 => row ++ row2
      }
    }
    Table(tableName, newTableDataFinal.flatten)
  }

  // TODO 1.8
  def join(other: Table)(col1: String, col2: String): Table = {
    Table(tableName, tableData)
  }

  // TODO 2.3
  def filter(f: FilterCond): Table = {
    val newData = tableData.filter { row =>
      f.eval(row).contains(true)
    }
    Table(tableName, newData)
  }

  // TODO 2.4
  def update(f: FilterCond, updates: Map[String, String]): Table = {
    val newData = tableData.map { row =>
      val data = f.eval(row).contains(true)
      if (data) {
        row ++ updates
      } else {
        row
      }
    }
    Table(tableName, newData)
  }

  // TODO 3.5
  // Implement indexing
  def apply(index: Int): Row = {
    tableData(index)
  }
}

object Table {
  // TODO 1.2
  def fromCSV(csv: String): Table = {
    val lines = csv.split("\n").toList
    val hdr = lines.head.split(",").toList
    val tableData = lines.drop(1).map { row =>
      val vals = row.split(",").toList
      hdr.zip(vals).toMap
    }
    Table("?", tableData)
  }

  // TODO 1.9
  def apply(name: String, s: String): Table = {
    val sol = fromCSV(s)
    new Table(name, sol.tableData)
  }
}