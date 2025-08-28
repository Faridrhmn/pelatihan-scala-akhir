package utils

import play.api.libs.json.{JsValue, Json, Writes}
import play.api.mvc.Result
import play.api.mvc.Results._

object ResponseHelper {

  // Success response dengan data
  def success(message: String, data: JsValue, extra: Map[String, JsValue] = Map()): Result = {
    Ok(Json.obj(
      "status" -> "success",
      "message" -> message,
      "data" -> data
    ) ++ Json.toJsObject(extra))
  }

  // Success response tanpa data
  def success(message: String): Result = {
    Ok(Json.obj(
      "status" -> "success",
      "message" -> message
    ))
  }

  // Error (BadRequest)
  def badRequest(message: String): Result = {
    BadRequest(Json.obj(
      "status" -> "error",
      "message" -> message
    ))
  }

  // Error (NotFound)
  def notFound(message: String): Result = {
    NotFound(Json.obj(
      "status" -> "error",
      "message" -> message
    ))
  }

  // Server error
  def serverError(message: String): Result = {
    InternalServerError(Json.obj(
      "status" -> "error",
      "message" -> message
    ))
  }
}
