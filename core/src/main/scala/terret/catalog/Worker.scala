package terret.catalog

import terret.model.ModelKey

/** Which model `drive/run` passes to the harness. Unset keeps the harness default. */
enum Worker:
  case Unset
  case Selected(key: ModelKey)

object Worker:
  def select(raw: String): Either[WorkerReject, Worker] =
    if raw.isEmpty || raw.exists(c => c.isWhitespace || c < ' ' || c > 126) then Left(WorkerReject.Illegal)
    else Right(Worker.Selected(ModelKey(raw)))

  def accept(worker: Worker): Boolean = worker match
    case Worker.Unset         => true
    case Worker.Selected(key) => select(key.value).isRight
end Worker

enum WorkerReject:
  case Illegal
