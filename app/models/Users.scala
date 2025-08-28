package models

import anorm.*
import anorm.SqlParser.{get, scalar}
import anorm.SQL
import org.postgresql.util.PSQLException
import play.api.db.DBApi
import play.api.libs.json.{Json, OFormat}
import utils.Helpers

import javax.inject.Inject

case class Users(
                  id_users: Long,
                  name: String,
                  email: String,
                  city_id: Long,
                  address: String
                )

class UsersData @Inject(
   DBApi: DBApi
){
  implicit val userFormat: OFormat[Users] = Json.format[Users]
  private val db = DBApi.database("default")

  val userParser: RowParser[Users] =
    (get[Long]("id_users") ~ // sebagai parser saat ke json
      get[String]("name") ~
      get[String]("email") ~
      get[Long]("city_id") ~
      get[String]("address")
      ).map { case id_users ~ name ~ email ~ city_id ~ address =>
      Users(id_users, name, email, city_id, address)
    }

  def addUsers(users: Users): (Option[Any], String) = db.withConnection { implicit c =>
    var id: Option[Long] = None
    var message = ""

    val data: Map[String, Any]= Map (
      "name" -> users.name,
      "email" -> users.email,
      "city_id" -> users.city_id,
      "address" -> users.address,
    )
    
    Helpers.insertDB("users", data)
  }

  def updatedUsers(users: Users): (Int, String) = db.withConnection { implicit c =>

    val data: Map[String, Any] = Map(
      "name" -> users.name,
      "email" -> users.email,
      "city_id" -> users.city_id,
      "address" -> users.address,
    )

    val condition = s"id_users = ${users.id_users}"
    Helpers.updateDB("users", data, condition)
  }

  def getUsersById(id: Long): Option[Users] = db.withConnection { implicit c =>

    val sqlQuery =
      s""" SELECT *
         |FROM users
         |WHERE users.id_users = {id}
         |""".stripMargin

    SQL(sqlQuery).on("id" -> id).as[Option[Users]](userParser.singleOpt)
  }

  def getUsersList(): (List[Users], Long) = db.withConnection { implicit c =>
    val sqlQuery: String = s"""SELECT * FROM users"""

    val sqlCount = """SELECT COUNT(*) FROM users""".stripMargin
    val total = SQL(sqlCount).as(scalar[Long].single)

    val list = SQL(sqlQuery).as(userParser.*)

    (list, total)
  }

  def deleteUser(id: Long): (Int, String) = db.withConnection { implicit c =>
    val condition = s"id_users = $id"
    Helpers.deleteDB("users", condition)
  }

}