package models

import anorm.*
import anorm.SqlParser.{get, scalar}
import anorm.SQL
import org.postgresql.util.PSQLException
import play.api.db.DBApi
import play.api.libs.json.{Json, OFormat}
import utils.Helpers

import javax.inject.Inject

case class CraftType(
                      id_craft_type: Long,
                      name: String,
                      description: String
                    )
class CraftTypeData @Inject(
     DBApi: DBApi
) {
  implicit val craftTypeFormat: OFormat[CraftType] = Json.format[CraftType]
  private val db = DBApi.database("default")

  val craftTypeParser: RowParser[CraftType] =
    (get[Long]("id_craft_type") ~ // sebagai parser saat ke json
      get[String]("name") ~
      get[String]("description")
      ).map { case id_craft_type ~ name ~ description =>
      CraftType(id_craft_type, name, description)
    }

  def addCraftType(craftType: CraftType): (Option[Any], String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "name" -> craftType.name,
      "description" -> craftType.description,
    )

    Helpers.insertDB("craft_type", data)
  }

  def updatedCraftType(craftType: CraftType): (Int, String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "name" -> craftType.name,
      "description" -> craftType.description,
    )

    val condition = s"id_craft_type = ${craftType.id_craft_type}"
    Helpers.updateDB("craft_type", data, condition)
  }

  def getCraftTypeById(id: Long): Option[CraftType] = db.withConnection { implicit c =>

    val sqlQuery =
      s""" SELECT *
         |FROM craft_type
         |WHERE craft_type.id_craft_type = {id}
         |""".stripMargin

    SQL(sqlQuery).on("id" -> id).as[Option[CraftType]](craftTypeParser.singleOpt)
  }

  def getCraftTypeList(): (List[CraftType], Long) = db.withConnection { implicit c =>
    val sqlQuery: String = s"""SELECT * FROM craft_type"""

    val sqlCount = """SELECT COUNT(*) FROM craft_type""".stripMargin
    val total = SQL(sqlCount).as(scalar[Long].single)

    val list = SQL(sqlQuery).as(craftTypeParser.*)

    (list, total)
  }

  def deleteCraftType(id: Long): (Int, String) = db.withConnection { implicit c =>
    val condition = s"id_craft_type = $id"
    Helpers.deleteDB("craft_type", condition)
  }

}
