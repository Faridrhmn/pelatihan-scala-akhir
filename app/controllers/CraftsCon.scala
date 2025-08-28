package controllers

import models.{Crafts, CraftsData}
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
class CraftsCon @Inject()(
   val controllerComponents: ControllerComponents,
   craftsData: CraftsData
   )extends BaseController {
  import craftsData.craftFormat

  def addCrafts(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get

    val craftParams = Crafts(
      id_crafts = -1,
      title = (param \ "title").as[String],
      artist = (param \ "artist").asOpt[String],
      craft_type_id = (param \ "craft_type_id").asOpt[Long],
      description = (param \ "description").asOpt[String],
      price = (param \ "price").as[Long],
      image_url = (param \ "image_url").asOpt[String],
      stock = (param \ "stock").as[Long]
    )

    val res: (Option[Any], String) = craftsData.addCrafts(craftParams)

    res match {
      case (Some(id: Long), msg) =>
        success(msg, Json.obj("id" -> id))
      case (None, msg) =>
        badRequest(msg)
    }
  }

  def editCrafts(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.getOrElse(Json.obj())

    val craftsParam = Crafts(
      id_crafts = (param \ "id_crafts").asOpt[Long].getOrElse(-1),
      title = (param \ "title").as[String],
      artist = (param \ "artist").asOpt[String],
      craft_type_id = (param \ "craft_type_id").asOpt[Long],
      description = (param \ "description").asOpt[String],
      price = (param \ "price").as[Long],
      image_url = (param \ "image_url").asOpt[String],
      stock = (param \ "stock").as[Long]
    )

    if (craftsParam.id_crafts == -1) {
      badRequest("ID Crafts tidak valid")
    } else {
      val (count, msg) = craftsData.updatedCrafts(craftsParam)

      if (count > 0) {
        success(msg, Json.obj("id" -> craftsParam.id_crafts))
      } else {
        badRequest("ID Crafts tidak ditemukan")
      }
    }
  }

  def getDetailCrafts(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Crafts tidak valid")
    } else {
      val res: Option[Crafts] = craftsData.getCraftsById(id)

      craftsData.getCraftsById(id) match {
        case Some(crafts) => success("Get Detail Crafts berhasil", Json.toJson(crafts))
        case None => notFound("Data Crafts tidak ditemukan")
      }
    }
  }

  def getListCrafts(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>

    val (listCrafts, total) = craftsData.getCraftsList()
    success(
      "Berhasil Mendapatkan data",
      Json.obj(
        "crafts" -> Json.toJson(listCrafts),
        "total" -> total
      )
    )
  }

  def deleteCrafts(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Crafts tidak valid")
    } else {
      val (count, msg) = craftsData.deleteCrafts(id)

      if (count > 0) {
        success("Hapus Crafts berhasil")
      } else {
        notFound("Data Crafts tidak ditemukan")
      }
    }
  }

}
