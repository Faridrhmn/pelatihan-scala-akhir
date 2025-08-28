package controllers

import models.{Cart, CartData}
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
class CartCon @Inject()(
    val controllerComponents: ControllerComponents,
    cartData: CartData
  ) extends BaseController {
  import cartData.cartFormat

  def addCart(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get // Ini untuk body raw json
    
    val cartParams = Cart(
      id_cart = -1,
      user_id = (param \ "user_id").asOpt[Long],
      price = (param \ "price").as[Double],
      status = (param \ "status").as[String],
      created_at = (param \ "created_at").asOpt[LocalDateTime],
      updated_at = (param \ "created_at").asOpt[LocalDateTime]
    )

    val res: (Option[Any], String) = cartData.addCart(cartParams)

    res match {
      case (Some(id: Long), msg) =>
        success(msg, Json.obj("id" -> id))
      case (None, msg) =>
        badRequest(msg)
    }
  }

  def editCart(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.getOrElse(Json.obj())

    val cartParam = Cart(
      id_cart = (param \ "id").asOpt[Long].getOrElse(-1),
      user_id = (param \ "user_id").asOpt[Long],
      price = (param \ "price").as[Double],
      status = (param \ "status").as[String],
      created_at = (param \ "created_at").asOpt[LocalDateTime],
      updated_at = (param \ "created_at").asOpt[LocalDateTime]
    )
    println(s"cartParam.id_cart = ${cartParam.id_cart}")
    println(s"cartParam.user_id = ${cartParam.user_id}")

    if (cartParam.id_cart == -1) {
      badRequest("ID Keranjang tidak valid")
    } else {
      val (count, msg) = cartData.updatedCart(cartParam)

      if (count > 0) {
        success(msg, Json.obj("id" -> cartParam.id_cart))
      } else {
        badRequest("ID Keranjang tidak ditemukan")
      }
    }
  }

  def getDetailCart(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Keranjang tidak valid")
    } else {
      val res: Option[Cart] = cartData.getCartById(id)

      cartData.getCartById(id) match {
        case Some(cart) => success("Get Detail Keranjang berhasil", Json.toJson(cart))
        case None => notFound("Data Keranjang tidak ditemukan")
      }
    }
  }

  def getListCart(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>

    val (listCart, total) = cartData.getCartList()
    success(
      "Berhasil Mendapatkan data",
      Json.obj(
        "cart" -> Json.toJson(listCart),
        "total" -> total
      )
    )
  }

  def deleteCart(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Keranjang tidak valid")
    } else {
      val (count, msg) = cartData.deleteCart(id)

      if (count > 0) {
        success("Hapus Users berhasil")
      } else {
        notFound("Data Users tidak ditemukan")
      }
    }
  }


}
