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

case class Cart(
                  id_cart: Long,
                  user_id: Option[Long],
                  price: Double,
                  status: String,
                  created_at: Option[LocalDateTime],
                  updated_at: Option[LocalDateTime],
                  users: Option[Users] = None
                )

class CartData @Inject(
  DBApi : DBApi,
  usersData: UsersData
){
  import usersData.userFormat
  implicit val cartFormat: OFormat[Cart] = Json.format[Cart]
  private val db = DBApi.database("default")

  val cartParser: RowParser[Cart] =
    (get[Long]("id_cart") ~ // sebagai parser saat ke json
      get[Option[Long]]("user_id") ~
      get[Double]("price") ~
      get[String]("status") ~
      get[Option[LocalDateTime]]("created_at") ~
      get[Option[LocalDateTime]]("updated_at") ~
      usersData.userParser.?
      ).map { case id_cart ~ user_id ~ price ~ status ~ created_at ~  updated_at ~ user =>
      Cart(id_cart, user_id, price, status, created_at,  updated_at, user)
    }

  def addCart(cart : Cart): (Option[Any], String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "user_id" -> cart.user_id.orNull,
      "price" -> cart.price,
      "status" -> cart.status,
    )

    Helpers.insertDB("cart", data)
  }

  def updatedCart(cart: Cart): (Int, String) = db.withConnection { implicit c =>
    
    val data: Map[String, Any] = Map(
      "user_id" -> cart.user_id.orNull,
      "price" -> cart.price,
      "status" -> cart.status,
    )

    val condition = s"id_cart = ${cart.id_cart}"
    Helpers.updateDB("cart", data, condition)
  }

  def getCartById(id: Long): Option[Cart] = db.withConnection { implicit c =>

    val sqlQuery =
      s""" SELECT ca.*, us.*
         |FROM cart ca
         |LEFT JOIN users us ON (us.id_users = ca.user_id)
         |WHERE ca.id_cart = {id}
         |""".stripMargin

    SQL(sqlQuery).on("id" -> id).as[Option[Cart]](cartParser.singleOpt)
  }

  def getCartList(): (List[Cart], Long) = db.withConnection { implicit c =>
    val sqlQuery: String = s"""SELECT * FROM cart"""

    val sqlCount = """SELECT COUNT(*) FROM cart""".stripMargin
    val total = SQL(sqlCount).as(scalar[Long].single)
    
    val list = SQL(sqlQuery).as(cartParser.*)

    (list, total)
  }

  def deleteCart(id: Long): (Int, String) = db.withConnection { implicit c =>
    val condition = s"id_users = $id"
    Helpers.deleteDB("cart", condition)
  }
}