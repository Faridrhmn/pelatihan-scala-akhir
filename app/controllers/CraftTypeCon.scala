package controllers

import models.{CraftType, CraftTypeData}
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
class CraftTypeCon @Inject() (
  val controllerComponents: ControllerComponents,
  craftTypeData: CraftTypeData
  )extends BaseController{

  import craftTypeData.craftTypeFormat
  val accessLogger: Logger = Logger(this.getClass)
  accessLogger.warn("accessing usercon")

  def addCraftType(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get // Ini untuk body raw json
    // hitungan disini
    val craftTypeParams = CraftType(
      id_craft_type = -1,
      name = (param \ "name").as[String],
      description = (param \ "description").as[String]
    )

    val res: (Option[Any], String) = craftTypeData.addCraftType(craftTypeParams)

    res match {
      case (Some(id: Long), msg) =>
        success(msg, Json.obj("id" -> id))
      case (None, msg) =>
        badRequest(msg)
    }
  }

  def editCraftType(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.getOrElse(Json.obj())

    val craftTypeParam = CraftType(
      id_craft_type = (param \ "id").asOpt[Long].getOrElse(-1),
      name = (param \ "name").as[String],
      description = (param \ "description").as[String]
    )

    if (craftTypeParam.id_craft_type == -1) {
      badRequest("ID Jenis Barang tidak valid")
    } else {
      val (count, msg) = craftTypeData.updatedCraftType(craftTypeParam)

      if (count > 0) {
        success(msg, Json.obj("id" -> craftTypeParam.id_craft_type))
      } else {
        badRequest("ID Jenis Barang tidak ditemukan")
      }
    }
  }

  def getListCraftType(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>

    val (listCraftType, total) = craftTypeData.getCraftTypeList()
    success(
      "Berhasil Mendapatkan data",
      Json.obj(
        "craft_type" -> Json.toJson(listCraftType),
        "total" -> total
      )
    )
  }

  def getDetailCraftType(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Jenis Barang tidak valid")
    } else {
      val res: Option[CraftType] = craftTypeData.getCraftTypeById(id)

      craftTypeData.getCraftTypeById(id) match {
        case Some(craftType) => success("Get Detail Jenis Barang berhasil", Json.toJson(craftType))
        case None => notFound("Data Jenis Barang tidak ditemukan")
      }
    }
  }

  def deleteCraftType(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Jenis Barang tidak valid")
    } else {
      val (count, msg) = craftTypeData.deleteCraftType(id)

      if (count > 0) {
        success("Hapus Jenis Barang berhasil")
      } else {
        notFound("Data Jenis Barang tidak ditemukan")
      }
    }
  }
  
}
