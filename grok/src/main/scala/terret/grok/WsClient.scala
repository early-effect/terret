package terret.grok

import terret.harness.{HarnessFailure, ProtocolFault}
import zio.json.*
import zio.json.ast.Json
import zio.{Exit, IO, Scope, UIO, ZIO, durationInt}

import java.net.URI
import java.net.http.{HttpClient, WebSocket}
import java.nio.ByteBuffer
import java.util.concurrent.{CompletableFuture, CompletionStage, LinkedBlockingQueue}
import java.util.concurrent.atomic.AtomicReference

object WsClient:
  private val connectTimeout = 5.seconds
  private val incomplete     = HarnessFailure.Protocol(ProtocolFault.Incomplete)

  def connect(bind: AcpBind): ZIO[Scope, HarnessFailure, RpcPipe] =
    ZIO.uninterruptibleMask { restore =>
      for
        listener <- ZIO.succeed(Listener())
        client   <- ZIO
          .attemptBlocking(HttpClient.newBuilder().connectTimeout(connectTimeout).build())
          .mapError(_ => incomplete)
        once <- (ZIO.attempt(listener.abort()).ignore *> stopClient(client)).memoize
        stop = once.uninterruptible
        _      <- ZIO.addFinalizer(stop)
        socket <- restore(upgrade(bind, client, listener)).onExit {
          case Exit.Success(_) => ZIO.unit
          case Exit.Failure(_) => stop
        }
      yield new RpcPipe:
        def read: IO[HarnessFailure, Option[Json]] =
          ZIO.attemptBlockingInterrupt(listener.take()).mapError(_ => incomplete).flatMap {
            case None       => ZIO.none
            case Some(text) =>
              ZIO
                .fromEither(text.fromJson[Json])
                .mapBoth(_ => HarnessFailure.Protocol(ProtocolFault.Malformed), Some(_))
          }

        def write(json: Json): IO[HarnessFailure, Unit] =
          ZIO.fail(incomplete).when(listener.ended) *>
            ZIO.fromCompletableFuture(socket.sendText(json.toJson, true)).mapError(_ => incomplete).unit

        def close: UIO[Unit] = stop
    }

  private def upgrade(bind: AcpBind, client: HttpClient, listener: Listener): IO[HarnessFailure, WebSocket] =
    ZIO.uninterruptibleMask { restore =>
      ZIO
        .attempt {
          client
            .newWebSocketBuilder()
            .header("Authorization", s"Bearer ${bind.secret}")
            .buildAsync(URI.create(s"ws://${bind.host}:${bind.port}/"), listener)
        }
        .mapError(_ => incomplete)
        .flatMap { pending =>
          restore(ZIO.fromCompletableFuture(pending).mapError(_ => incomplete).timeoutFail(incomplete)(connectTimeout))
            .onExit {
              case Exit.Success(_) => ZIO.unit
              case Exit.Failure(_) => ZIO.succeed(pending.cancel(true)).unit
            }
        }
    }

  private def stopClient(client: HttpClient): UIO[Unit] =
    ZIO.attemptBlocking {
      client.shutdownNow()
      client.awaitTermination(1.second)
      ()
    }.ignore
end WsClient

private final class Listener extends WebSocket.Listener:
  import Listener.State

  private val inbound = LinkedBlockingQueue[Option[String]]()
  private val pending = StringBuilder()
  private val state   = AtomicReference[State](State.Connecting)

  def ended: Boolean = state.get() match
    case State.Connecting | State.Connected(_) => false
    case State.PeerEnded(_) | State.Closed     => true

  def take(): Option[String] =
    val next = inbound.take()
    if next.isEmpty then inbound.offer(None)
    next

  def abort(): Unit =
    val socket = synchronized {
      inbound.clear()
      inbound.offer(None)
      state.getAndSet(State.Closed) match
        case State.Connected(ws)             => Some(ws)
        case State.PeerEnded(found)          => found
        case State.Connecting | State.Closed => None
    }
    socket.foreach(_.abort())

  override def onOpen(webSocket: WebSocket): Unit =
    // onOpen transfers the socket before the upgrade future can notify its consumer.
    val attached = synchronized {
      state.get() match
        case State.Connecting =>
          state.set(State.Connected(webSocket))
          true
        case State.Connected(_) | State.PeerEnded(_) | State.Closed => false
    }
    if attached then webSocket.request(1) else webSocket.abort()

  override def onText(webSocket: WebSocket, data: CharSequence, last: Boolean): CompletionStage[Void] =
    synchronized {
      if !ended then
        pending.append(data)
        if last then
          val text = pending.toString
          pending.clear()
          inbound.offer(Some(text))
          ()
    }
    webSocket.request(1)
    done

  override def onBinary(webSocket: WebSocket, data: ByteBuffer, last: Boolean): CompletionStage[Void] =
    webSocket.request(1)
    done

  override def onClose(webSocket: WebSocket, statusCode: Int, reason: String): CompletionStage[Void] =
    synchronized(finish())
    done

  override def onError(webSocket: WebSocket, error: Throwable): Unit =
    synchronized(finish())
    ()

  private def finish(): Unit =
    state.get() match
      case State.Connecting                  => end(None)
      case State.Connected(ws)               => end(Some(ws))
      case State.PeerEnded(_) | State.Closed => ()

  private def end(socket: Option[WebSocket]): Unit =
    state.set(State.PeerEnded(socket))
    inbound.offer(None)
    ()

  private def done: CompletionStage[Void] = CompletableFuture.completedFuture(null)
end Listener

private object Listener:
  enum State:
    case Connecting, Closed
    case Connected(socket: WebSocket)
    case PeerEnded(socket: Option[WebSocket])
