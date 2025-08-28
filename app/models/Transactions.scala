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

case class Transactions(
     id_transactions: Long,
     cart_id: Option[Long],
     cart_price: Option[Double],
     delivery_service_price : Double,
     total_price: Double,
     created_at: Option[LocalDateTime],
     updated_at: Option[LocalDateTime],
     cart: Option[Cart] = None
)

class TransactionsData @Inject(
   DBApi : DBApi,
   cartData: CartData
) {
  import cartData.cartFormat

  implicit val transactionsFormat: OFormat[Transactions] = Json.format[Transactions]
  private val db = DBApi.database("default")

  val transactionsParser: RowParser[Transactions] =
    (get[Long]("id_transactions") ~ // sebagai parser saat ke json
      get[Option[Long]]("cart_id") ~
      get[Option[Double]]("cart_price") ~
      get[Double]("delivery_service_price") ~
      get[Double]("total_price") ~
      get[Option[LocalDateTime]]("created_at") ~
      get[Option[LocalDateTime]]("updated_at") ~
      cartData.cartParser.?
      ).map { case id_transactions ~ cart_id ~ cart_price ~ delivery_service_price ~ total_price ~ created_at ~ updated_at ~ cart =>
      Transactions(id_transactions, cart_id, cart_price, delivery_service_price, total_price, created_at, updated_at, cart)
    }

  def addTransactions(transactions: Transactions): (Option[Any], String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "cart_id" -> transactions.cart_id,
      "cart_price" -> transactions.cart_price,
      "delivery_service_price" -> transactions.delivery_service_price,
      "total_price" -> transactions.total_price,
    )

    Helpers.insertDB("transactions", data)
  }

  def updatedTransactions(transactions: Transactions): (Int, String) = db.withConnection { implicit c =>
    val data: Map[String, Any] = Map(
      "cart_id" -> transactions.cart_id,
      "cart_price" -> transactions.cart_price,
      "delivery_service_price" -> transactions.delivery_service_price,
      "total_price" -> transactions.total_price,
    )

    val condition = s"id_transactions = ${transactions.id_transactions}"
    Helpers.updateDB("transactions", data, condition)
  }

  def getTransactionsById(id: Long): Option[Transactions] = db.withConnection { implicit c =>

    val sqlQuery =
      s""" SELECT tr.*, ca.*
         |FROM transactions tr
         |LEFT JOIN cart ca ON (ca.id_cart = tr.cart_id)
         |WHERE tr.id_transactions = {id}
         |""".stripMargin

    SQL(sqlQuery).on("id" -> id).as[Option[Transactions]](transactionsParser.singleOpt)
  }

  def getTransactionsList(): (List[Transactions], Long) = db.withConnection { implicit c =>
    val sqlQuery: String = s"""SELECT * FROM transactions"""

    val sqlCount = """SELECT COUNT(*) FROM transactions""".stripMargin
    val total = SQL(sqlCount).as(scalar[Long].single)

    val list = SQL(sqlQuery).as(transactionsParser.*)

    (list, total)
  }

  def deleteTransactions(id: Long): (Int, String) = db.withConnection { implicit c =>
    val condition = s"id_transactions = $id"
    Helpers.deleteDB("transactions", condition)
  }

}