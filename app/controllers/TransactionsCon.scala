package controllers

import models.{Transactions, TransactionsData}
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
class TransactionsCon @Inject()(
   val controllerComponents: ControllerComponents,
   transactionsData: TransactionsData
  ) extends BaseController {
  import transactionsData.transactionsFormat

  def addTransactions(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.get // Ini untuk body raw json
    val transactionsParams = Transactions(
      id_transactions = -1,
      cart_id = (param \ "cart_id").asOpt[Long],
      cart_price = (param \ "cart_price").asOpt[Double],
      delivery_service_price = (param \ "delivery_service_price").as[Double],
      total_price = (param \ "total_price").as[Double],
      created_at = (param \ "created_at").asOpt[LocalDateTime],
      updated_at = (param \ "created_at").asOpt[LocalDateTime]
    )

    val res: (Option[Any], String) = transactionsData.addTransactions(transactionsParams)

    res match {
      case (Some(id: Long), msg) =>
        success(msg, Json.obj("id" -> id))
      case (None, msg) =>
        badRequest(msg)
    }
  }

  def editTransactions(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    val param = request.body.asJson.getOrElse(Json.obj())

    val transactionsParam = Transactions(
      id_transactions = (param \ "id").asOpt[Long].getOrElse(-1),
      cart_id = (param \ "cart_id").asOpt[Long],
      cart_price = (param \ "cart_price").asOpt[Double],
      delivery_service_price = (param \ "delivery_service_price").as[Double],
      total_price = (param \ "total_price").as[Double],
      created_at = (param \ "created_at").asOpt[LocalDateTime],
      updated_at = (param \ "created_at").asOpt[LocalDateTime]
    )

    if (transactionsParam.id_transactions == -1) {
      badRequest("ID Transactions tidak valid")
    } else {
      val (count, msg) = transactionsData.updatedTransactions(transactionsParam)

      if (count > 0) {
        success(msg, Json.obj("id" -> transactionsParam.id_transactions))
      } else {
        badRequest("ID Transactions tidak ditemukan")
      }
    }
  }

  def getDetailTransactions(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Transactions tidak valid")
    } else {
      val res: Option[Transactions] = transactionsData.getTransactionsById(id)

      transactionsData.getTransactionsById(id) match {
        case Some(transactions) => success("Get Detail Transactions berhasil", Json.toJson(transactions))
        case None => notFound("Data Transactions tidak ditemukan")
      }
    }
  }

  def getListTransactions(): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>

    val (listTransactions, total) = transactionsData.getTransactionsList()
    success(
      "Berhasil Mendapatkan data",
      Json.obj(
        "transactions" -> Json.toJson(listTransactions),
        "total" -> total
      )
    )
  }

  def deleteTransactions(id: Long): Action[AnyContent] = Action { implicit request: Request[AnyContent] =>
    if (id == -1) {
      badRequest("ID Transaction tidak valid")
    } else {
      val (count, msg) = transactionsData.deleteTransactions(id)

      if (count > 0) {
        success("Hapus Transaction berhasil")
      } else {
        notFound("Data Transaction tidak ditemukan")
      }
    }
  }

}
