package controllers

import models.{CartCrafts, CartCraftsData}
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
class CartCraftsCon @Inject()(
     val controllerComponents: ControllerComponents,
     cartCraftsData: CartCraftsData
  )extends BaseController {
  import cartCraftsData.cartCraftsFormat

  def addCartCrafts(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get
    val cartCraftsParams = CartCrafts(
      id_cart_crafts = -1,
      cart_id = (param \ "cart_id").asOpt[Long],
      crafts_id = (param \ "crafts_id").asOpt[Long],
      qty = (param \ "qty").as[Long],
      unit_price = (param \ "unit_price").as[Long],
      total_price = (param \ "total_price").as[Long]
    )

    val res: (Option[Any], String) = cartCraftsData.addCartCrafts(cartCraftsParams)

    res match {
      case (Some(id: Long), msg) =>
        success(msg, Json.obj("id" -> id))
      case (None, msg) =>
        badRequest(msg)
    }
  }

  def editCartCrafts(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.getOrElse(Json.obj())

    val cartCraftsParam = CartCrafts(
      id_cart_crafts = (param \ "id").asOpt[Long].getOrElse(-1),
      cart_id = (param \ "cart_id").asOpt[Long],
      crafts_id = (param \ "crafts_id").asOpt[Long],
      qty = (param \ "qty").as[Long],
      unit_price = (param \ "unit_price").as[Long],
      total_price = (param \ "total_price").as[Long]
    )

    if (cartCraftsParam.id_cart_crafts == -1) {
      badRequest("ID Cart Crafts tidak valid")
    } else {
      val (count, msg) = cartCraftsData.updatedCartCrafts(cartCraftsParam)

      if (count > 0) {
        success(msg, Json.obj("id" -> cartCraftsParam.id_cart_crafts))
      } else {
        badRequest("ID Cart Crafts tidak ditemukan")
      }
    }
  }

  def getDetailCartCrafts(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Cart Crafts tidak valid")
    } else {
      val res: Option[CartCrafts] = cartCraftsData.getCartCraftsById(id)
      cartCraftsData.getCartCraftsById(id) match {
        case Some(cartCrafts) => success("Get Detail Cart Crafts berhasil", Json.toJson(cartCrafts))
        case None => notFound("Data Cart Crafts tidak ditemukan")
      }
    }
  }

  def getListCartCrafts(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>

    val (listCartCrafts, total) = cartCraftsData.getCartCraftsList()
    success(
      "Berhasil Mendapatkan data",
      Json.obj(
        "cart_crafts" -> Json.toJson(listCartCrafts),
        "total" -> total
      )
    )
  }

  def getListCartCraftsByIdUser(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>

    val (listCartCrafts, total) = cartCraftsData.getCartCraftsByIdCart(id)
    success(
      "Berhasil Mendapatkan data",
      Json.obj(
        "cart_crafts" -> Json.toJson(listCartCrafts),
        "total" -> total
      )
    )
  }

  def deleteCartCrafts(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Cart Crafts tidak valid")
    } else {
      val (count, msg) = cartCraftsData.deleteCartCraft(id)

      if (count > 0) {
        success("Hapus Cart Crafts berhasil")
      } else {
        notFound("Data Cart Crafts tidak ditemukan")
      }
    }
  }


}
