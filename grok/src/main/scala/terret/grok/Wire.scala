package terret.grok

import terret.harness.{ProtocolFault, RpcRejection}
import zio.json.*
import zio.json.ast.Json
import zio.Chunk

import scala.util.Try

enum Wire:
  case Call(id: Json, method: String, params: Json)
  case Note(method: String, params: Json)
  case Ok(id: Json, result: Json)
  case Err(id: Json, reason: RpcRejection)

object Wire:
  def request[A: JsonEncoder](id: Int, method: String, params: A): Json =
    request(Json.Num(BigDecimal(id)), method, params)

  def request[A: JsonEncoder](id: Json, method: String, params: A): Json =
    frame(Some(id), Some(method), Some(ast(params)), None)

  def notify[A: JsonEncoder](method: String, params: A): Json =
    frame(None, Some(method), Some(ast(params)), None)

  private def ast[A: JsonEncoder](value: A): Json =
    summon[JsonEncoder[A]].toJsonAST(value).getOrElse(Json.Null)

  private def frame(id: Option[Json], method: Option[String], params: Option[Json], result: Option[Json]): Json =
    Json.Obj(
      Chunk(
        "jsonrpc" -> Json.Str("2.0")
      ) ++ id.map("id" -> _) ++ method.map(name => "method" -> Json.Str(name)) ++ params.map("params" -> _) ++
        result.map("result" -> _)
    )

  def ok(id: Json, result: Json): Json =
    Json.Obj(
      "jsonrpc" -> Json.Str("2.0"),
      "id"      -> id,
      "result"  -> result,
    )

  def fail(id: Json, code: Int, message: String): Json =
    Json.Obj(
      "jsonrpc" -> Json.Str("2.0"),
      "id"      -> id,
      "error"   -> Json.Obj("code" -> Json.Num(BigDecimal(code)), "message" -> Json.Str(message)),
    )

  val methodNotFound: Int = -32601
  val invalidParams: Int  = -32602

  def parse(json: Json): Either[ProtocolFault, Wire] =
    json match
      case obj: Json.Obj =>
        val method = JsonFields.str(obj, "method")
        val id     = JsonFields.field(obj, "id").filter(_ != Json.Null)
        val params = JsonFields.field(obj, "params").getOrElse(Json.Obj())
        val result = JsonFields.field(obj, "result")
        val error  = JsonFields.field(obj, "error")
        (method, id, result, error) match
          case (Some(name), Some(found), _, _)                => Right(Wire.Call(found, name, params))
          case (Some(name), None, _, _)                       => Right(Wire.Note(name, params))
          case (None, Some(found), None, Some(err: Json.Obj)) => rejection(found, err)
          case (None, Some(found), Some(value), None)         => Right(Wire.Ok(found, value))
          case _                                              => Left(ProtocolFault.Malformed)
      case _ => Left(ProtocolFault.Malformed)

  def sameId(left: Json, right: Json): Boolean =
    (left, right) match
      case (Json.Num(x), Json.Num(y)) => x.compareTo(y) == 0
      case (Json.Str(x), Json.Str(y)) => x == y
      case _                          => left == right

  def isUpdate(method: String): Boolean =
    method match
      case "session/update" | "_x.ai/session/update" | "x.ai/session/update" => true
      case _                                                                 => false

  private def rejection(id: Json, error: Json.Obj): Either[ProtocolFault, Wire] =
    val code = JsonFields.field(error, "code").flatMap {
      case Json.Num(number) => Try(number.intValueExact()).toOption
      case _                => None
    }
    code.zip(JsonFields.str(error, "message")) match
      case Some((found, message)) =>
        Right(Wire.Err(id, RpcRejection.bounded(found, message, JsonFields.field(error, "data"))))
      case None => Left(ProtocolFault.Malformed)
end Wire
