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

case class CartCrafts(
                   id_cart_crafts: Long,
                   cart_id: Option[Long],
                   crafts_id: Option[Long],
                   qty: Long,
                   unit_price: Long,
                   total_price: Long,
                   cart: Option[Cart] = None,
                   crafts: Option[Crafts] = None
                 )

class CartCraftsData @Inject(
   DBApi : DBApi,
   cartData: CartData,
   craftsData: CraftsData
){

  import cartData.cartFormat
  import craftsData.craftFormat

  implicit val cartCraftsFormat: OFormat[CartCrafts] = Json.format[CartCrafts]
  private val db = DBApi.database("default")

  val cartCraftsParser: RowParser[CartCrafts] =
    (get[Long]("id_cart_crafts") ~ // sebagai parser saat ke json
      get[Option[Long]]("cart_id") ~
      get[Option[Long]]("crafts_id") ~
      get[Long]("qty") ~
      get[Long]("unit_price") ~
      get[Long]("total_price") ~
      cartData.cartParser.? ~
      craftsData.craftsParser.?
      ).map { case id_cart_crafts ~ cart_id ~ crafts_id ~ qty ~ unit_price ~ total_price ~ cart ~ crafts =>
      CartCrafts(id_cart_crafts, cart_id, crafts_id, qty, unit_price, total_price, cart, crafts)
    }

  def addCartCrafts(cartCrafts: CartCrafts): (Option[Any], String) = db.withConnection { implicit c =>

    val data: Map[String, Any] = Map(
      "cart_id" -> cartCrafts.cart_id.orNull,
      "crafts_id" -> cartCrafts.crafts_id.orNull,
      "qty" -> cartCrafts.qty,
      "unit_price" -> cartCrafts.unit_price,
      "total_price" -> cartCrafts.total_price,
    )

    Helpers.insertDB("cart_crafts", data)
  }

  def updatedCartCrafts(cartCrafts: CartCrafts): (Int, String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "cart_id" -> cartCrafts.cart_id.orNull,
      "crafts_id" -> cartCrafts.crafts_id.orNull,
      "qty" -> cartCrafts.qty,
      "unit_price" -> cartCrafts.unit_price,
      "total_price" -> cartCrafts.total_price,
    )

    val condition = s"id_cart_crafts = ${cartCrafts.id_cart_crafts}"
    Helpers.updateDB("cart_crafts", data, condition)
  }

  def getCartCraftsById(id: Long): Option[CartCrafts] = db.withConnection { implicit c =>

    val sqlQuery =
      s""" SELECT cc.*, ca.*, cr.*
         |FROM cart_crafts cc
         |LEFT JOIN cart ca ON (ca.id_cart = cc.cart_id)
         |LEFT JOIN crafts cr ON (cr.id_crafts = cc.crafts_id)
         |WHERE cc.id_cart_crafts = {id}
         |""".stripMargin

    SQL(sqlQuery).on("id" -> id).as[Option[CartCrafts]](cartCraftsParser.singleOpt)
  }

  def getCartCraftsByIdCart(id: Long): (List[CartCrafts], Long) = db.withConnection { implicit c =>

    val sqlQuery =
      """SELECT cc.*, ca.*, cr.*
        |FROM cart_crafts cc
        |LEFT JOIN cart ca ON (ca.id_cart = cc.cart_id)
        |LEFT JOIN crafts cr ON (cr.id_crafts = cc.crafts_id)
        |WHERE cc.cart_id = {id}
  """.stripMargin


    //    val sqlQuery: String = s"""SELECT * FROM cart_crafts"""

    val sqlCount = """SELECT COUNT(*) FROM cart_crafts WHERE cart_id = {id}""".stripMargin
    val total = SQL(sqlCount).on("id" -> id).as(scalar[Long].single)

    val list = SQL(sqlQuery).on("id" -> id).as(cartCraftsParser.*)

    (list, total)

//    SQL(sqlQuery).on("id" -> id).as[Option[CartCrafts]](cartCraftsParser.*)
  }

  def getCartCraftsList(): (List[CartCrafts], Long) = db.withConnection { implicit c =>
    val sqlQuery: String = s"""SELECT * FROM cart_crafts"""

    val sqlCount = """SELECT COUNT(*) FROM cart_crafts""".stripMargin
    val total = SQL(sqlCount).as(scalar[Long].single)

    val list = SQL(sqlQuery).as(cartCraftsParser.*)

    (list, total)
  }

  def deleteCartCraft(id: Long): (Int, String) = db.withConnection { implicit c =>
    val condition = s"id_cart_crafts = $id"
    Helpers.deleteDB("cart_crafts", condition)
  }

}