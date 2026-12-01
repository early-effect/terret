package terret.app.watch

import heddle.http.{Body, Form, Method, Request, Response, Status}
import heddle.mcp.approval.{ChallengeFault, StepUp}
import heddle.oauth.passkey.{PasskeyStoreError, UserVerification}
import heddle.route.{Handler, PathDsl, Routes}
import terret.app.AuthLog
import terret.mcp.HttpStepUp
import zio.json.*
import zio.json.ast.Json
import zio.ZIO

private[app] object WatchEnrollment:
  def routes(enrollment: PasskeyEnrollment, csrf: CsrfTokens): Routes[AuthLog & WatchViewer & StepUp.Env, Nothing] =
    import PathDsl.*
    Routes(
      Method.POST / "watch" / "passkeys" / "begin" -> Handler.fromFunctionZIO { request =>
        WatchRoutes.identified {
          WatchRoutes.mutate(csrf, request) { form =>
            viewer(request, form) { actor =>
              enrollment
                .start(actor)
                .fold(refused, options => started(options, enrollment.policy.rpId, enrollment.policy.userVerification))
            }
          }
        }
      },
      Method.POST / "watch" / "passkeys" / "complete" -> Handler.fromFunctionZIO { request =>
        WatchRoutes.identified {
          HttpStepUp
            .prepareWatchPost(request)
            .foldZIO(
              ZIO.succeed(_),
              prepared =>
                WatchRoutes.mutate(csrf, prepared.request) { form =>
                  viewer(prepared.request, form) { actor =>
                    registration(form) match
                      case None        => ZIO.succeed(error(Status.BadRequest, "registration_invalid"))
                      case Some(reply) =>
                        enrollment
                          .complete(actor, reply)(prepared.approve(enrollment.policy))
                          .fold(
                            {
                              case response: Response       => response
                              case failure: EnrollmentError => refused(failure)
                            },
                            _ => json(Status.Ok, Json.Obj("enrolled" -> Json.Bool(true))),
                          )
                  }
                },
            )
        }
      },
    )

  private def viewer[R](request: Request, form: Form)(
      use: EnrollmentViewer => ZIO[R, Nothing, Response]
  )(using actor: WatchViewer): ZIO[R, Nothing, Response] =
    val found = for
      origin <- request.header("Origin")
      token  <- WatchRoutes.tokenOf(request, form)
    yield EnrollmentViewer(actor, origin, token)
    found.fold[ZIO[R, Nothing, Response]](ZIO.succeed(error(Status.Unauthorized, "registration_denied")))(use)

  private def registration(form: Form): Option[RegistrationReply] =
    def field(name: String, max: Int): Option[String] = form.getAll(name).toList match
      case value :: Nil if value.nonEmpty && value.length <= max => Some(value)
      case _                                                     => None
    for
      challenge <- field("challenge", 36)
      id        <- field("credentialId", 1364)
      client    <- field("clientDataJSON", 8192)
      attested  <- field("attestationObject", 16384)
    yield RegistrationReply(challenge, id, client, attested)

  private def started(options: RegistrationOptions, rpId: String, verification: UserVerification): Response =
    val uv = verification match
      case UserVerification.Required  => "required"
      case UserVerification.Preferred => "preferred"
    json(
      Status.Ok,
      Json.Obj(
        "challenge"          -> Json.Str(options.issued.challenge),
        "expiresAt"          -> Json.Num(options.issued.expiresAt),
        "rpId"               -> Json.Str(rpId),
        "userVerification"   -> Json.Str(uv),
        "userHandle"         -> Json.Str(PasskeyEnrollment.base64(options.userHandle)),
        "excludeCredentials" -> Json.Arr(options.excluded.map(id => Json.Str(PasskeyEnrollment.base64(id)))),
      ),
    )

  private def refused(failure: EnrollmentError): Response = failure match
    case EnrollmentError.OriginsMissing  => error(Status.Forbidden, "registration_origins_missing")
    case EnrollmentError.Origin          => error(Status.Forbidden, "registration_origin_denied")
    case EnrollmentError.BootstrapClosed => error(Status.Forbidden, "registration_denied")
    case EnrollmentError.Challenge(ChallengeFault.Unavailable) =>
      error(Status.ServiceUnavailable, "registration_unavailable")
    case EnrollmentError.Challenge(ChallengeFault.Expired) => error(Status.Forbidden, "registration_expired")
    case EnrollmentError.Challenge(ChallengeFault.Unknown | ChallengeFault.Replay | ChallengeFault.Mismatch) =>
      error(Status.Forbidden, "registration_challenge_denied")
    case EnrollmentError.Invalid(_)                         => error(Status.BadRequest, "registration_invalid")
    case EnrollmentError.Store(PasskeyStoreError.Duplicate) => error(Status.Conflict, "registration_duplicate")
    case EnrollmentError.Store(_) => error(Status.ServiceUnavailable, "registration_unavailable")

  private def error(status: Status, code: String): Response = json(status, Json.Obj("error" -> Json.Str(code)))

  private def json(status: Status, value: Json.Obj): Response =
    Response(status).withBody(Body.json(value.toJson)).withHeader("Cache-Control", "no-store")
end WatchEnrollment
