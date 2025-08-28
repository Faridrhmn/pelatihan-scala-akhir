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
import transactions.{OrderData, CartCraftsTransactions}

@Singleton
class OrderCon @Inject()(
      val controllerComponents: ControllerComponents,
      orderData : OrderData
   )extends BaseController{
  import orderData.cartCraftsParser

  def addCartCraftsTrx(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get
    val cartCraftsParams = CartCraftsTransactions(
      id_cart_crafts = -1,
      cart_id = (param \ "cart_id").asOpt[Long],
      crafts_id = (param \ "crafts_id").asOpt[Long],
      qty = (param \ "qty").as[Long],
      unit_price = (param \ "unit_price").as[Long],
      total_price = (param \ "total_price").as[Long]
    )
    val res: (Option[Long], String) = orderData.addCartCraftsTransactions(cartCraftsParams)
    res match
      case (Some(id), msg) =>
        Ok(Json.obj(
          "message" -> msg,
          "data" -> Json.obj(
            "id" -> id
          )
        ))
      case (None, msg) =>
        BadRequest(Json.obj(
          "message" -> msg
        ))
  }

  def updatedCartCraftsTrx(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get
    val cartCraftsParams = CartCraftsTransactions(
      id_cart_crafts = (param \ "id").asOpt[Long].getOrElse(-1),
      cart_id = (param \ "cart_id").asOpt[Long],
      crafts_id = (param \ "crafts_id").asOpt[Long],
      qty = (param \ "qty").as[Long],
      unit_price = (param \ "unit_price").as[Long],
      total_price = (param \ "total_price").as[Long]
    )
    val res: (Option[Long], String) = orderData.updateCartCraftsTransactions(cartCraftsParams)
    res match
      case (Some(id), msg) =>
        Ok(Json.obj(
          "message" -> msg,
          "data" -> Json.obj(
            "id" -> id
          )
        ))
      case (None, msg) =>
        BadRequest(Json.obj(
          "message" -> msg
        ))
  }

  def deleteCartCraftsTrx(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      BadRequest(Json.obj("message" -> "ID cart crafts tidak valid"))
    } else {
      val res: (Option[Long]) = orderData.deleteCartCraftsTransactions(id)

      res match
        case Some(brg) =>
          Ok(Json.obj(
            "message" -> "Delete cart crafts berhasil"
          ))
        case None => NotFound(Json.obj("message" -> "Data tidak ditemukan"))
    }
  }

  def makeOrder(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      BadRequest(Json.obj("message" -> "ID keranjang tidak valid"))
    } else {
      val res: (Option[Long]) = orderData.buyCart(id)

      res match
        case Some(brg) =>
          Ok(Json.obj(
            "message" -> "Order keranjang berhasil"
          ))
        case None => NotFound(Json.obj("message" -> "Data tidak ditemukan"))
    }
  }


}
