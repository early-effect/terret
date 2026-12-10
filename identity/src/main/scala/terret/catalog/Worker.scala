package terret.catalog

import terret.model.ModelKey
import zio.json.JsonCodec

/** Which model `drive/run` passes to the harness. Unset keeps the harness default. */
enum Worker derives JsonCodec:
  case Unset
  case Selected(key: ModelKey)

object Worker:
  def select(raw: String): Either[WorkerReject, Worker] =
    ModelKey.from(raw).left.map(_ => WorkerReject.Illegal).map(Worker.Selected(_))

  def accept(worker: Worker): Boolean = worker match
    case Worker.Unset         => true
    case Worker.Selected(key) => ModelKey.from(key.value).isRight
end Worker

enum WorkerReject:
  case Illegal
