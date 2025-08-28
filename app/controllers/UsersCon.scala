package controllers

import models.{Users, UsersData}
import play.api.libs.json.Json
import play.api.mvc.{Action, AnyContent, BaseController, ControllerComponents, Request}

import java.io.File
import java.time.LocalDateTime
import javax.inject.{Inject, Singleton}
import scala.concurrent.ExecutionContext
import play.api.Logger
import kong.unirest.Unirest
import utils.ResponseHelper._

@Singleton
class UsersCon @Inject() (
   val controllerComponents: ControllerComponents,
   usersData : UsersData
  )extends BaseController{

  import usersData.userFormat
  val accessLogger: Logger = Logger(this.getClass)
  accessLogger.warn("accessing usercon")

  def addUsers(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get // Ini untuk body raw json
    // hitungan disini
    val userParams = Users(
      id_users = -1,
      name = (param \ "name").as[String],
      email = (param \ "email").as[String],
      city_id = (param \ "city_id").as[Long],
      address = (param \ "address").as[String]
    )

    val res: (Option[Any], String) = usersData.addUsers(userParams)

    res match {
      case (Some(id: Long), msg) =>
        success(msg, Json.obj("id" -> id))
      case (None, msg) =>
        badRequest(msg)
    }
  }

  def editUsers(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.getOrElse(Json.obj())

    val usersParam = Users(
      id_users = (param \ "id").asOpt[Long].getOrElse(-1),
      name = (param \ "name").as[String],
      email = (param \ "email").as[String],
      city_id = (param \ "city_id").as[Long],
      address = (param \ "address").as[String]
    )

    println(s"usersParam.id_users = ${usersParam.id_users}")
    println(s"usersParam.city_id = ${usersParam.city_id}")
    
    if (usersParam.id_users == -1) {
      badRequest("ID Users tidak valid")
    } else {
      val (count, msg) = usersData.updatedUsers(usersParam)

      if (count > 0) {
        success(msg, Json.obj("id" -> usersParam.id_users))
      } else {
        badRequest("ID user tidak ditemukan")
      }
    }
  }

  def getDetailUsers(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Users tidak valid")
    } else {
      usersData.getUsersById(id) match {
        case Some(user) => success("Get Detail Users berhasil", Json.toJson(user))
        case None => notFound("Data Users tidak ditemukan")
      }
    }
  }

  def getListUsers(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>

    val (listUsers, total) = usersData.getUsersList()

    success(
      "Berhasil Mendapatkan data",
      Json.obj(
        "users" -> Json.toJson(listUsers),
        "total" -> total
      )
    )
  }

  def deleteUsers(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Users tidak valid")
    } else {
      val (count, msg) = usersData.deleteUser(id)

      if (count > 0) {
        success("Hapus Users berhasil")
      } else {
        notFound("Data Users tidak ditemukan")
      }
    }
  }


}
