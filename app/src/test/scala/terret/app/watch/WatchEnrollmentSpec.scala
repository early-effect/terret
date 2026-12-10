package terret.app.watch

import heddle.crypto.{Digest, P256}
import heddle.http.{Body, Form, Method, Request, Response}
import heddle.mcp.approval.{ChallengeStore, StepUp}
import heddle.mcp.events.WebhookTransport
import heddle.mcp.protocol.{ClientRequest, Message, Methods, ProtocolVersion, RequestId, ToolName}
import heddle.mcp.transport.Http
import heddle.oauth.passkey.{PasskeyPolicy, PasskeyStore, Passkeys, UserVerification}
import heddle.route.{Handler, PathDsl, Routes}
import terret.Terret
import terret.app.{AccessActor, AccessError, AccessGate, AccessJwt, AuthLog, Ingress, WatchOrigin}
import terret.config.TerretConfig
import terret.hooks.Hooks
import terret.mcp.{EventsKey, HttpStepUp, Opened, TerretMcp}
import terret.memory.{InMemory, Script}
import terret.milestone.Milestones
import terret.workspace.Workspace
import zio.json.*
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, IO, ZIO, ZLayer, durationInt}

import java.math.BigInteger
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.security.{AlgorithmParameters, KeyFactory, MessageDigest, Signature}
import java.security.spec.{ECGenParameterSpec, ECParameterSpec, ECPrivateKeySpec}
import java.util.HexFormat

object WatchEnrollmentSpec extends ZIOSpecDefault:
  private val Origin   = "https://watch.example"
  private val RpId     = "watch.example"
  private val Policy   = PasskeyPolicy(RpId, Set(Origin), UserVerification.Required)
  private val Owner    = "verified-owner-token"
  private val Begin    = "/watch/passkeys/begin"
  private val Complete = "/watch/passkeys/complete"

  private[watch] enum Fault:
    case Fixture, MissingChallenge, Signing

  def spec = suite("watch enrollment")(
    test(
      "one-time setup enrolls only key one, then native assertion signs in and the cookie expires or can be revoked"
    ) {
      import PathDsl.*
      val check =
        for
          enrollment <- ZIO.service[PasskeyEnrollment]
          csrf       <- CsrfTokens.make
          origin     <- ZIO.fromEither(WatchOrigin.from(Origin))
          challenges <- ZIO.service[ChallengeStore].provide(ChallengeStore.memory)
          sessions   <- WatchSessions.make
          setup      <- WatchBootstrap.start(enrollment).someOrFail(Fault.Fixture)
          key        <- ZIO.fromOption(EventsKey.from("enrollment-test-key")).orElseFail(Fault.Fixture)
          login = new BrowserLogin(origin, sessions, Some(PasskeyLogin(enrollment, challenges)), None, Some(setup._1))
          home  = Routes(Method.GET / "watch" -> Handler.fromFunctionZIO { _ =>
            ZIO.serviceWithZIO[WatchViewer](who => csrf.issue(who.id).map(Response.text(_)))
          })
          routes = Ingress.tunnel(
            Routes.empty,
            home ++ WatchEnrollment.routes(enrollment, csrf),
            WatchRoutes.assets,
            key,
            WatchAuth(false, Some(login), csrf, Policy.origins),
          )
          page    <- routes(browser(Request.get("/watch/login")))
          preAuth <- cookie(page, WatchCookie.Login)
          claim = browser(post("/watch/bootstrap", preAuth, "code" -> setup._2))
            .addCookie("__Host-" + WatchCookie.Login, preAuth)
          wrongCsrf <- routes(
            browser(post("/watch/bootstrap", "wrong", "code" -> setup._2))
              .addCookie("__Host-" + WatchCookie.Login, preAuth)
          )
          claims <- routes(claim).zipPar(routes(claim))
          permit <- cookie(
            List(claims._1, claims._2).find(_.status.code == 303).getOrElse(Response.badRequest("no setup")),
            WatchCookie.Bootstrap,
          )
          setupPage <- routes(browser(Request.get("/watch/login")).addCookie("__Host-" + WatchCookie.Bootstrap, permit))
          actor     <- login
            .enrollmentViewer(browser(Request.get("/watch/login")).addCookie("__Host-" + WatchCookie.Bootstrap, permit))
            .someOrFail(Fault.Fixture)
          enrollCsrf <- csrf.issue(actor.id)
          set = (req: Request) => browser(req).addCookie("__Host-" + WatchCookie.Bootstrap, permit)
          privateWatch <- routes(set(Request.get("/watch")))
          started      <- routes(set(post(Begin, enrollCsrf))).flatMap(challengeOf)
          enrolled     <- routes(set(registration(enrollCsrf, started, 1)))
          closed       <- routes(set(post(Begin, enrollCsrf)))
          newCode      <- WatchBootstrap.start(enrollment)
          loginPage    <- routes(browser(Request.get("/watch/login")))
          start = (path: String, fields: Seq[(String, String)]) =>
            browser(post(path, preAuth, fields*)).addCookie("__Host-" + WatchCookie.Login, preAuth)
          challenge <- routes(start("/watch/login/begin", Nil)).flatMap(challengeOf)
          proof     <- signedEnvelope(challenge)
          complete = start("/watch/login/complete", Seq("assertion" -> proof))
          wrongBrowser <- routes(
            browser(post("/watch/login/complete", "A" * 43, "assertion" -> proof))
              .addCookie("__Host-" + WatchCookie.Login, "A" * 43)
          )
          loggedIn <- routes(complete)
          replayed <- routes(complete)
          token    <- cookie(loggedIn, WatchCookie.Session)
          tampered <- routes(
            sessionRequest(Request.get("/watch"), token.dropRight(1) + (if token.endsWith("A") then "B" else "A"))
          )
          authenticated <- routes(sessionRequest(Request.get("/watch"), token))
          logoutCsrf    <- ZIO.fromOption(authenticated.body.text).orElseFail(Fault.Fixture)
          wrongLogout   <- routes(sessionRequest(post("/watch/logout", "wrong"), token))
          signedOut     <- routes(sessionRequest(post("/watch/logout", logoutCsrf), token))
          revoked       <- routes(sessionRequest(Request.get("/watch"), token))
          later         <- routes(start("/watch/login/begin", Nil))
            .flatMap(challengeOf)
            .flatMap(challenge => signedEnvelope(challenge))
          fresh <- routes(start("/watch/login/complete", Seq("assertion" -> later)))
            .flatMap(cookie(_, WatchCookie.Session))
          _       <- TestClock.adjust(WatchSessions.Lifetime)
          expired <- routes(sessionRequest(Request.get("/watch"), fresh))
        yield assertTrue(
          page.body.text.exists(_.contains("One-time enrollment code")),
          wrongCsrf.status.code == 401,
          List(claims._1.status.code, claims._2.status.code).sorted == List(303, 401),
          setupPage.body.text.exists(_.contains("data-watch-bootstrap")),
        ) && assertTrue(
          privateWatch.status.code == 303,
          privateWatch.header("Location").contains("/watch/login"),
          enrolled.status.code == 200,
          closed.status.code == 401,
        ) && assertTrue(
          newCode.isEmpty,
          loginPage.body.text.exists(_.contains("Sign in with a passkey")),
          loginPage.body.text.forall(!_.contains("One-time enrollment code")),
          wrongBrowser.status.code == 401,
        ) && assertTrue(
          replayed.status.code == 401,
          loggedIn.headers
            .getAll("Set-Cookie")
            .exists(line =>
              line.startsWith("__Host-" + WatchCookie.Session) &&
                line.contains("HttpOnly; SameSite=Strict; Secure")
            ),
          tampered.status.code == 303,
          authenticated.status.code == 200,
        ) && assertTrue(
          wrongLogout.status.code == 401,
          signedOut.status.code == 303,
          signedOut.headers.setCookies.exists(c => c.name == "__Host-" + WatchCookie.Session && c.maxAge.contains(0L)),
          revoked.status.code == 303,
        ) && assertTrue(
          expired.status.code == 303
        )
      check.provide(enrollmentServices(Policy, None))
    },
    test("an owner session from GitHub can enroll key one without claiming the bootstrap code") {
      val check = for
        enrollment <- ZIO.service[PasskeyEnrollment]
        csrf       <- CsrfTokens.make
        origin     <- ZIO.fromEither(WatchOrigin.from(Origin))
        sessions   <- WatchSessions.make
        bootstrap  <- WatchBootstrap.start(enrollment).someOrFail(Fault.Fixture)
        key        <- ZIO.fromOption(EventsKey.from("enrollment-test-key")).orElseFail(Fault.Fixture)
        session    <- sessions.issue("github:owner").someOrFail(Fault.Fixture)
        token      <- csrf.issue(session._2.viewer)
        login  = new BrowserLogin(origin, sessions, None, None, Some(bootstrap._1))
        routes = Ingress.tunnel(
          Routes.empty,
          WatchEnrollment.routes(enrollment, csrf),
          WatchRoutes.assets,
          key,
          WatchAuth(false, Some(login), csrf, Policy.origins),
        )
        challenge       <- routes(sessionRequest(post(Begin, token), session._1)).flatMap(challengeOf)
        first           <- routes(sessionRequest(registration(token, challenge, 1), session._1))
        closed          <- bootstrap._1.exchange(bootstrap._2)
        secondChallenge <- routes(sessionRequest(post(Begin, token), session._1)).flatMap(challengeOf)
        second          <- routes(sessionRequest(registration(token, secondChallenge, 2), session._1))
      yield assertTrue(first.status.code == 200, closed.isEmpty, code(second).contains(StepUp.ApprovalRequired))
      check.provide(enrollmentServices(Policy, None))
    },
    test("bootstrap registers one credential, and only an exact fresh assertion by that credential approves another") {
      withRoutes() { (routes, store, token) =>
        for
          started   <- routes(post(Begin, token))
          challenge <- challengeOf(started)
          firstRequest = registration(token, challenge, 1)
          first  <- routes(firstRequest)
          next   <- routes(post(Begin, token))
          second <- challengeOf(next)
          request = registration(token, second, 2)
          unsigned           <- routes(request)
          approval           <- challengeOf(unsigned)
          impostor           <- signed(request, approval, id = 2)
          denied             <- routes(impostor)
          pending            <- store.get(bytes(2))
          fresh              <- routes(request).flatMap(challengeOf)
          substituted        <- signed(registration(token, second, 3), fresh)
          mismatch           <- routes(substituted)
          signedRequest      <- signed(request, fresh)
          success            <- routes(signedRequest)
          replay             <- routes(signedRequest)
          repeatRegistration <- routes(firstRequest).flatMap(challengeOf)
          repeatRequest      <- signed(firstRequest, repeatRegistration)
          spent              <- routes(repeatRequest)
          row                <- store.get(bytes(2))
          other              <- store.get(bytes(3))
        yield assertTrue(
          started.status.code == 200,
          started.header("Cache-Control").contains("no-store"),
          first.status.code == 200,
          field(next, "excludeCredentials").contains(Json.Arr(Json.Str(b64(bytes(1))))),
        ) && assertTrue(
          unsigned.status.code == 403,
          code(unsigned).contains(StepUp.ApprovalRequired),
          code(denied).contains(StepUp.UnknownCredential),
          pending.isEmpty,
        ) && assertTrue(
          code(mismatch).contains(StepUp.Mismatch),
          success.status.code == 200,
          row.exists(_.userHandle.exists(_.length == 32)),
          other.isEmpty,
        ) && assertTrue(
          code(replay).contains(StepUp.Replay),
          code(spent).contains("registration_challenge_denied"),
        )
      }
    },
    test("with a passkey enrolled, keyed MCP open skips approval but watch steering and enrollment do not") {
      ZIO.scoped {
        val secret = "enrollment-test-key"
        for
          memory  <- InMemory.make(Script.echo)
          terret  <- Terret.make(memory, TerretConfig.closed, Hooks.identity)
          key     <- ZIO.fromOption(EventsKey.from(secret)).orElseFail(Fault.Fixture)
          served  <- ZIO.fromEither(TerretMcp.served(terret, "test", key = Some(key)))
          space   <- ZIO.fromEither(Workspace.from("/work"))
          streams <- WatchStreams.make
          steer   <- Steer.make(terret, Chunk(space))
          csrf    <- CsrfTokens.make
          token   <- csrf.issue(AccessJwt.viewer(Owner))
          env     <- (
            enrollmentServices(Policy, None) ++
              served.mcp.eventsLayer ++ WebhookTransport.unavailable ++ Milestones.live
          ).build
          result <- (for
            enrollment <- ZIO.service[PasskeyEnrollment]
            watch = HttpStepUp.watch(WatchRoutes.routes(terret, streams, steer, csrf), Policy) ++
              WatchEnrollment.routes(enrollment, csrf)
            routes = Ingress.tunnel(
              served.routes,
              watch,
              WatchRoutes.assets,
              key,
              WatchAuth(true, None, csrf, Policy.origins),
            )
            challenge <- routes(post(Begin, token)).flatMap(challengeOf)
            enrolled  <- routes(registration(token, challenge, 1))
            first     <- enrollment.store.get(bytes(1))
            tool = ToolName("open")
            id   = RequestId.Num(1)
            args = Json.Obj("workspace" -> Json.Str(space.path.toString), "allow" -> Json.Arr())
            call = Request
              .post("/mcp", Body.json(Message.stateless(id, ClientRequest.CallTool(tool, args)).json.toJson))
              .withHeader("Content-Type", "application/json")
              .withHeader(Http.ProtocolHeader, ProtocolVersion.Current.value)
              .withHeader(Http.MethodHeader, Methods.CallTool)
              .withHeader(Http.NameHeader, tool.value)
              .withHeader("Accept", "application/json")
              .withHeader(EventsKey.Header, secret)
            mcp    <- routes(call)
            text   <- mcp.body.utf8
            opened <- terret.list
            watchOpen = post("/watch/open", token, "workspace" -> space.path.toString)
            unsignedWatch <- routes(watchOpen)
            beforeWatch   <- terret.list
            approvedWatch <- challengeOf(unsignedWatch).flatMap(signed(watchOpen, _))
            sent          <- routes(approvedWatch)
            afterWatch    <- terret.list
            next          <- routes(post(Begin, token)).flatMap(challengeOf)
            register = registration(token, next, 2)
            unsignedSecond <- routes(register)
            pending        <- enrollment.store.get(bytes(2))
            approvedSecond <- challengeOf(unsignedSecond).flatMap(signed(register, _))
            added          <- routes(approvedSecond)
            second         <- enrollment.store.get(bytes(2))
          yield
            val openedByMcp = text.fromJson[Json].toOption.flatMap(json => Message.decode(json).toOption).exists {
              case Message.Result(`id`, body) =>
                val decoded = body.get("structuredContent").flatMap(_.as[Opened].toOption)
                !body.get("isError").contains(Json.Bool(true)) &&
                opened.exists(session => decoded.exists(_.session == session.id.value))
              case _ => false
            }
            assertTrue(enrolled.status.code == 200, first.nonEmpty, mcp.status.code == 200, openedByMcp) && assertTrue(
              opened.length == 1,
              unsignedWatch.status.code == 403,
              code(unsignedWatch).contains(StepUp.ApprovalRequired),
              beforeWatch == opened,
            ) && assertTrue(
              sent.status.code == 200,
              afterWatch.length == 2,
              unsignedSecond.status.code == 403,
              code(unsignedSecond).contains(StepUp.ApprovalRequired),
            ) && assertTrue(
              pending.isEmpty,
              added.status.code == 200,
              second.nonEmpty,
            )
          ).provideEnvironment(env)
        yield result
      }
    },
    test("two simultaneous bootstrap completions can enroll only one credential") {
      withRoutes() { (routes, store, token) =>
        for
          a       <- routes(post(Begin, token)).flatMap(challengeOf)
          b       <- routes(post(Begin, token)).flatMap(challengeOf)
          results <- routes(registration(token, a, 1)).zipPar(routes(registration(token, b, 2)))
          found   <- ZIO.foreach(List(1, 2))(id => store.get(bytes(id)))
        yield assertTrue(
          List(results._1.status.code, results._2.status.code).sorted == List(200, 403),
          found.count(_.nonEmpty) == 1,
        )
      }
    },
    test("Access, request origin, same-site checks and CSRF gate registration") {
      withRoutes() { (routes, _, token) =>
        for
          unauth      <- routes(post(Begin, token).withHeader(AccessActor.Header, "wrong"))
          csrf        <- routes(post(Begin, "wrong"))
          wrong       <- routes(post(Begin, token).withHeader("Origin", "http://watch.example"))
          cross       <- routes(post(Begin, token).withHeader("Sec-Fetch-Site", "cross-site"))
          began       <- routes(post(Begin, token)).flatMap(challengeOf)
          badEncoding <- routes(post(Complete, token).copy(body = Body.fromBytes(bytes(0xff))))
          invalid     <- routes(registration("wrong", began, 1))
          denied      <- routes(registration(token, began, 1).withHeader(AccessActor.Header, "wrong"))
          works       <- routes(registration(token, began, 1))
        yield assertTrue(
          unauth.status.code == 401,
          csrf.status.code == 401,
          code(wrong).contains("registration_origin_denied"),
          cross.status.code == 403,
        ) && assertTrue(
          badEncoding.status.code == 400,
          invalid.status.code == 401,
          denied.status.code == 401,
          works.status.code == 200,
        )
      }
    },
    test("watch displays enrollment state and removes the action when origins are missing") {
      def page(state: EnrollmentState) =
        WatchPage.render(
          Chunk.empty,
          None,
          Chunk.empty,
          WatchQuery.default.copy(view = WatchView.Account),
          None,
          "test-token",
          Chunk.empty,
          state,
        )
      for
        empty    <- page(EnrollmentState.Empty)
        enrolled <- page(EnrollmentState.Enrolled)
        disabled <- page(EnrollmentState.Disabled)
      yield assertTrue(
        empty.contains("No passkeys enrolled."),
        empty.contains("data-enroll-passkey"),
        enrolled.contains("Approve additional enrollment with an existing passkey."),
        enrolled.contains("data-enroll-passkey"),
      ) && assertTrue(
        disabled.contains("Passkey enrollment is disabled until an allowed origin is configured."),
        !disabled.contains("data-enroll-passkey"),
      )
    },
    test("an empty origin set disables both enrollment routes") {
      withRoutes(Policy.copy(origins = Set.empty)) { (routes, _, token) =>
        for
          start <- routes(post(Begin, token))
          done  <- routes(registration(token, "unused", 1))
        yield assertTrue(
          start.status.code == 403,
          done.status.code == 403,
          code(start).contains("registration_origins_missing"),
          code(done).contains("registration_origins_missing"),
        )
      }
    },
    test("invalid client data, attestation, flags, RP ID and P-256 keys consume their challenges without enrolling") {
      withRoutes() { (routes, store, token) =>
        val invalid = List[(String, String) => Request](
          (csrf, c) => registration(csrf, c, 1, origin = "https://elsewhere.example"),
          (csrf, c) => registration(csrf, c, 1, kind = "webauthn.get"),
          (csrf, c) => registration(csrf, c, 1, crossOrigin = true),
          (csrf, c) => registration(csrf, c, 1, embedded = "different"),
          (csrf, c) => registration(csrf, c, 1, attested = bytes(0xa0)),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(1, rp = "another.example")),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(1, flags = 0x44)),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(1, flags = 0x41)),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(1, flags = 0x05)),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(2)),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(1, curve = 2)),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(1, alg = 0x27)),
          (csrf, c) => registration(csrf, c, 1, attested = attestation(1, y = Chunk.fill(32)(0.toByte))),
        )
        for
          replies <- ZIO.foreach(invalid) { broken =>
            for
              c        <- routes(post(Begin, token)).flatMap(challengeOf)
              rejected <- routes(broken(token, c))
              replayed <- routes(registration(token, c, 1))
            yield code(rejected) -> code(replayed)
          }
          present <- store.get(bytes(1))
        yield assertTrue(
          replies.forall(_ == (Some("registration_invalid") -> Some("registration_challenge_denied"))),
          present.isEmpty,
        )
      }
    },
    test("expired challenges are denied, while preferred UV accepts UP without verification") {
      withRoutes(Policy.copy(userVerification = UserVerification.Preferred)) { (routes, _, token) =>
        for
          c       <- routes(post(Begin, token)).flatMap(challengeOf)
          _       <- TestClock.adjust(181.seconds)
          expired <- routes(registration(token, c, 1))
          fresh   <- routes(post(Begin, token)).flatMap(challengeOf)
          success <- routes(registration(token, fresh, 1, attested = attestation(1, flags = 0x41)))
        yield assertTrue(code(expired).contains("registration_expired"), success.status.code == 200)
      }
    },
    test("file-backed enrollment survives reopening and disables bootstrap for previously persisted credentials") {
      ZIO.scoped {
        for
          file <- ZIO.acquireRelease(ZIO.attempt(Files.createTempFile("passkey-enrollment-", ".json")))(path =>
            ZIO.attempt(Files.deleteIfExists(path)).ignore
          )
          initial <- withRoutes(path = Some(file)) { (routes, _, token) =>
            routes(post(Begin, token)).flatMap(challengeOf).flatMap(c => routes(registration(token, c, 1)))
          }
          saved  <- ZIO.serviceWithZIO[PasskeyStore](_.get(bytes(1))).provide(PasskeyStore.file(file.toString))
          denied <- withRoutes(path = Some(file)) { (routes, _, token) =>
            routes(post(Begin, token)).flatMap(challengeOf).flatMap(c => routes(registration(token, c, 2)))
          }
        yield assertTrue(initial.status.code == 200, saved.nonEmpty, code(denied).contains(StepUp.ApprovalRequired))
      }
    },
  )

  private type Env = AuthLog & AccessGate & StepUp.Env

  private def enrollmentServices(policy: PasskeyPolicy, path: Option[java.nio.file.Path]) =
    val access = ZLayer.succeed[AccessGate](new AccessGate:
      def allow(headers: heddle.http.header.Headers): IO[AccessError, Unit] =
        ZIO.fail(AccessError.Rejected).unless(headers.get(AccessActor.Header).contains(Owner)).unit)
    ZLayer.make[Env & PasskeyEnrollment](
      access,
      AuthLog.live,
      ChallengeStore.memory,
      Digest.live,
      P256.live,
      PasskeyEnrollment.layer(policy, path, "owner@example.org"),
      ZLayer.fromFunction((enrollment: PasskeyEnrollment) => enrollment.store),
      Passkeys.verifier(policy),
    )

  private def withRoutes[R, E, A](policy: PasskeyPolicy = Policy, path: Option[java.nio.file.Path] = None)(
      use: (Routes[Env, Nothing], PasskeyStore, String) => ZIO[R & Env, E, A]
  ) =
    val server = for
      enrollment <- ZIO.service[PasskeyEnrollment]
      csrf       <- CsrfTokens.make
      token      <- csrf.issue(AccessJwt.viewer(Owner))
      key        <- ZIO.fromOption(EventsKey.from("enrollment-test-key")).orElseFail(Fault.Fixture)
      result     <- use(
        Ingress.tunnel(
          Routes.empty,
          WatchEnrollment.routes(enrollment, csrf),
          WatchRoutes.assets,
          key,
          WatchAuth(true, None, csrf, policy.origins),
        ),
        enrollment.store,
        token,
      )
    yield result
    server.provideSomeLayer[R](enrollmentServices(policy, path))

  private def post(path: String, csrf: String, fields: (String, String)*): Request =
    Request
      .post(path, Body.form(Form((Seq("csrf" -> csrf) ++ fields)*)))
      .withHeader(AccessActor.Header, Owner)
      .withHeader("Host", RpId)
      .withHeader("Origin", Origin)
      .withHeader("Sec-Fetch-Site", "same-origin")
      .withHeader("Content-Type", "application/x-www-form-urlencoded")
      .withHeader("Accept", "application/json")

  private def registration(
      csrf: String,
      challenge: String,
      id: Int,
      origin: String = Origin,
      kind: String = "webauthn.create",
      crossOrigin: Boolean = false,
      embedded: String = "",
      attested: Chunk[Byte] = Chunk.empty,
  ): Request =
    val client = clientData(if embedded.isEmpty then challenge else embedded, kind, origin, crossOrigin)
    post(
      Complete,
      csrf,
      "challenge"         -> challenge,
      "credentialId"      -> b64(bytes(id)),
      "clientDataJSON"    -> b64(client),
      "attestationObject" -> b64(if attested.isEmpty then attestation(id) else attested),
    )

  private def browser(request: Request): Request =
    request.copy(headers = request.headers.remove(AccessActor.Header)).withHeader("Host", RpId)

  private def sessionRequest(request: Request, value: String): Request =
    browser(request).addCookie("__Host-" + WatchCookie.Session, value)

  private def cookie(response: Response, name: String): IO[Fault, String] =
    ZIO.fromOption(response.headers.setCookies.find(_.name == "__Host-" + name).map(_.value)).orElseFail(Fault.Fixture)

  private def signed(request: Request, challenge: String, id: Int = 1): IO[Fault, Request] =
    signedEnvelope(challenge, id).map(request.withHeader(HttpStepUp.Header, _))

  private[watch] def signedEnvelope(
      challenge: String,
      id: Int = 1,
      rpId: String = RpId,
      origin: String = Origin,
      flags: Int = 5,
  ): IO[Fault, String] =
    ZIO
      .attempt {
        val parameters = AlgorithmParameters.getInstance("EC")
        parameters.init(new ECGenParameterSpec("secp256r1"))
        val key = KeyFactory
          .getInstance("EC")
          .generatePrivate(new ECPrivateKeySpec(BigInteger.ONE, parameters.getParameterSpec(classOf[ECParameterSpec])))
        val signer = Signature.getInstance("SHA256withECDSAinP1363Format")
        val client = clientData(challenge, "webauthn.get", origin, false)
        val auth   = sha(utf8(rpId)) ++ bytes(flags, 0, 0, 0, 0)
        signer.initSign(key)
        signer.update((auth ++ sha(client)).toArray)
        val proof = Json.Obj(
          "credentialId"      -> Json.Str(b64(bytes(id))),
          "authenticatorData" -> Json.Str(b64(auth)),
          "clientDataJSON"    -> Json.Str(b64(client)),
          "signature"         -> Json.Str(b64(Chunk.fromArray(signer.sign()))),
        )
        Json.Obj("challenge" -> Json.Str(challenge), "assertion" -> proof).toJson
      }
      .mapError(_ => Fault.Signing)

  private def clientData(challenge: String, kind: String, origin: String, crossOrigin: Boolean): Chunk[Byte] =
    utf8(
      Json
        .Obj(
          "type"        -> Json.Str(kind),
          "challenge"   -> Json.Str(b64(utf8(challenge))),
          "origin"      -> Json.Str(origin),
          "crossOrigin" -> Json.Bool(crossOrigin),
        )
        .toJson
    )

  private val Gx = hex("6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296")
  private val Gy = hex("4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5")

  private def attestation(
      id: Int,
      rp: String = RpId,
      flags: Int = 0x45,
      curve: Int = 1,
      alg: Int = 0x26,
      y: Chunk[Byte] = Gy,
  ): Chunk[Byte] =
    val auth = sha(utf8(rp)) ++ bytes(flags) ++ Chunk.fill(20)(0.toByte) ++ bytes(0, 1, id) ++ cose(alg, curve, y)
    bytes(0xa3, 0x63) ++ utf8("fmt") ++ bytes(0x64) ++ utf8("none") ++ bytes(0x67) ++ utf8("attStmt") ++
      bytes(0xa0, 0x68) ++ utf8("authData") ++ bytes(0x58, auth.length) ++ auth

  private[watch] def registerFixture =
    ZIO.serviceWithZIO[PasskeyStore](_.register(bytes(1), cose(0x26, 1, Gy), None))

  private def cose(alg: Int, curve: Int, y: Chunk[Byte]): Chunk[Byte] =
    bytes(0xa5, 1, 2, 3, alg, 0x20, curve, 0x21, 0x58, 32) ++ Gx ++ bytes(0x22, 0x58, 32) ++ y

  private def challengeOf(response: Response): IO[Fault, String] =
    ZIO
      .fromOption(field(response, "challenge").collect { case Json.Str(value) => value })
      .orElseFail(Fault.MissingChallenge)

  private def field(response: Response, name: String): Option[Json] =
    response.body.text.flatMap(_.fromJson[Json.Obj].toOption).flatMap(_.get(name))

  private def code(response: Response): Option[String] = field(response, "error").collect { case Json.Str(value) =>
    value
  }
  private def bytes(values: Int*): Chunk[Byte]     = Chunk.fromIterable(values.map(_.toByte))
  private def utf8(value: String): Chunk[Byte]     = Chunk.fromArray(value.getBytes(UTF_8))
  private def b64(value: Chunk[Byte]): String      = PasskeyEnrollment.base64(value)
  private def sha(value: Chunk[Byte]): Chunk[Byte] =
    Chunk.fromArray(MessageDigest.getInstance("SHA-256").digest(value.toArray))
  private def hex(value: String): Chunk[Byte] = Chunk.fromArray(HexFormat.of().parseHex(value))
end WatchEnrollmentSpec
