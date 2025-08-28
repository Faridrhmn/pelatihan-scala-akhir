package models

import anorm.*
import anorm.SqlParser.{get, scalar}
import anorm.SQL
import org.postgresql.util.PSQLException
import play.api.db.DBApi
import play.api.libs.json.{Json, OFormat}
import utils.Helpers

import java.time.LocalDateTime
import javax.inject.Inject

case class Crafts(
    id_crafts: Long,
    title: String,
    artist: Option[String],
    craft_type_id: Option[Long],
    description: Option[String],
    price: Long,
    image_url: Option[String],
    stock: Long,
    craftType: Option[CraftType] = None
)

class CraftsData @Inject (
    DBApi: DBApi,
    craftTypeData: CraftTypeData
) {
  import craftTypeData.craftTypeFormat
  implicit val craftFormat: OFormat[Crafts] = Json.format[Crafts]
  private val db                            = DBApi.database("default")

  val craftsParser: RowParser[Crafts] =
    (get[Long]("id_crafts") ~ // sebagai parser saat ke json
      get[String]("title") ~
      get[Option[String]]("artist") ~
      get[Option[Long]]("craft_type_id") ~
      get[Option[String]]("description") ~
      get[Long]("price") ~
      get[Option[String]]("image_url") ~
      get[Long]("stock") ~
      craftTypeData.craftTypeParser.?).map {
      case id_crafts ~ title ~ artist ~ craft_type_id ~ description ~ price ~ image_url ~ stock ~ crafts =>
        Crafts(id_crafts, title, artist, craft_type_id, description, price, image_url, stock, crafts)
    }

  def addCrafts(crafts: Crafts): (Option[Any], String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "title"         -> crafts.title,
      "artist"        -> crafts.artist.orNull,
      "craft_type_id" -> crafts.craft_type_id.orNull,
      "description"   -> crafts.description.orNull,
      "price"         -> crafts.price,
      "image_url"     -> crafts.image_url.orNull,
      "stock"         -> crafts.stock
    )

    Helpers.insertDB("crafts", data)
  }

  def updatedCrafts(crafts: Crafts): (Int, String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "title"         -> crafts.title,
      "artist"        -> crafts.artist.orNull,
      "craft_type_id" -> crafts.craft_type_id.orNull,
      "description"   -> crafts.description.orNull,
      "price"         -> crafts.price,
      "image_url"     -> crafts.image_url.orNull,
      "stock"         -> crafts.stock
    )

    val condition = s"id_crafts = ${crafts.id_crafts}"
    Helpers.updateDB("crafts", data, condition)
  }

  def getCraftsById(id: Long): Option[Crafts] = db.withConnection { implicit c =>
    val sqlQuery =
      s""" SELECT cr.*, ct.*
         |FROM crafts cr
         |LEFT JOIN craft_type ct ON (ct.id_craft_type = cr.craft_type_id)
         |WHERE cr.id_crafts = {id}
         |""".stripMargin

    SQL(sqlQuery).on("id" -> id).as[Option[Crafts]](craftsParser.singleOpt)
  }

  def getCraftsList(): (List[Crafts], Long) = db.withConnection { implicit c =>
    val sqlQuery: String = s"""SELECT * FROM crafts"""

    val sqlCount = """SELECT COUNT(*) FROM crafts""".stripMargin
    val total    = SQL(sqlCount).as(scalar[Long].single)

    val list = SQL(sqlQuery).as(craftsParser.*)

    (list, total)
  }

  def deleteCrafts(id: Long): (Int, String) = db.withConnection { implicit c =>
    val condition = s"id_crafts = $id"
    Helpers.deleteDB("crafts", condition)
  }

}
