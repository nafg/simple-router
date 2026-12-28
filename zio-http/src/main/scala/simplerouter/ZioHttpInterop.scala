package simplerouter

import zio.http.*
import zio.http.codec.PathCodec
import zio.{Chunk, ZIO}

object ZioHttpInterop {

  /** A simplerouter `Path[A]` lowered for zio-http: the path-segment portion becomes a zio-http `PathCodec` so zio-http
    * matches segments natively, and the query-parameter portion is a residual function over the parsed `Location`.
    * Recombining the two yields the original `A`.
    *
    * @tparam A
    *   the value the original `Path` extracts as a whole
    */
  private trait ToZioRoute[A] {

    /** The value extracted by the path-segment portion alone */
    type PathValue

    def pathCodec: PathCodec[PathValue]
    def runQuery: (PathValue, Location) => Option[A]

    /** Build a `zio.http.Route`. Yields 400 if query parameters don't parse, 405 if no handler for the http method. */
    def apply[R, E](h: A => Option[SimpleHandler[R, E, Request, Response]]): zio.http.Route[R, E] =
      Method.ANY / pathCodec -> handler { (p: PathValue, req: Request) =>
        runQuery(p, urlToLocation(req.url)).flatMap(h) match {
          case None     => ZIO.succeed(Response.status(Status.BadRequest))
          case Some(sh) => sh.run(req.method, req).someOrElse(Response.status(Status.MethodNotAllowed))
        }
      }
  }

  private object ToZioRoute {
    private def apply[A, B](codec: PathCodec[B])(query: (B, Location) => Option[A]): ToZioRoute[A] =
      new ToZioRoute[A] {
        override type PathValue = B
        override def pathCodec = codec
        override def runQuery  = query
      }

    /** Wrap a `PathCodec` whose encode direction is never used. Decode failure is reported as a generic "invalid". */
    private def decodeOnly[A, B](codec: PathCodec[A])(decode: A => Option[B]): PathCodec[B] =
      codec.transformOrFail(decode(_).toRight("invalid"))(_ => Left("encode not supported"))

    /** Walk a simplerouter `Path[A]` and produce a `ToZioRoute[A]`: each path-segment node contributes to the
      * `PathCodec`; each query-parameter node contributes to the residual query function.
      */
    def of[A](path: simplerouter.Path[A]): ToZioRoute[A] =
      path match {
        case simplerouter.Path.Segment.Empty =>
          ToZioRoute(PathCodec.empty)((_, _) => Some(()))

        case path: simplerouter.Path.Segment.Literal[a] =>
          val next = of(path.next)
          ToZioRoute(PathCodec.literal(path.component) / next.pathCodec)(next.runQuery)

        case path: simplerouter.Path.Segment.Parameter[a, b] =>
          val next      = of(path.next)
          val pathCodec = decodeOnly(PathCodec.string("_"))(path.param.stringable.parse) / next.pathCodec
          ToZioRoute(pathCodec) { case ((a, subP), loc) => next.runQuery(subP, loc).map(a -> _) }

        case path: simplerouter.Path.QueryParameter.Optional[a, b] =>
          val next = of(path.next)
          ToZioRoute(next.pathCodec) { (p, loc) =>
            loc.takeParam(path.param.key) match {
              case None            => next.runQuery(p, loc).map(None -> _)
              case Some((s, loc2)) =>
                path.param.stringable.parse(s).flatMap(a => next.runQuery(p, loc2).map(Some(a) -> _))
            }
          }

        case path: simplerouter.Path.QueryParameter.Repeated[a, b] =>
          val next = of(path.next)
          ToZioRoute(next.pathCodec) { (p, loc) =>
            val (values, loc2) = loc.takeParams(path.params.key)
            next.runQuery(p, loc2).map(values.flatMap(path.params.stringable.parse) -> _)
          }

        case simplerouter.Path.Segment.All =>
          ToZioRoute(decodeOnly(PathCodec.trailing)(p => Some(p.segments.toList)))((p, _) => Some(p -> ()))
      }
  }

  private def urlToLocation(url: URL) =
    Location(
      path = url.path.segments.toList,
      query = url.queryParams.map.toList.flatMap { case (k, vs) => vs.map(v => k -> v) }
    )

  /** The relative URL of `location`, with its path normalized as by `Location.normalized`.
    *
    * @throws java.lang.IllegalArgumentException
    *   if the normalized path has an empty segment before its last one, as in `/a//b`, which a `zio.http.Path` cannot
    *   hold
    */
  def locationToUrl(location: Location): URL = {
    val path = location.normalized.path
    require(!path.dropRight(1).contains(""), s"ZIO HTTP cannot represent the empty path segment in $location")
    URL(
      path = path.foldLeft(zio.http.Path.root)(_ / _),
      kind = URL.Location.Relative,
      // Given plain strings as values, QueryParams discards a key's earlier values when one is blank
      queryParams = QueryParams(location.query.map { case (k, v) => k -> Chunk(v) }*)
    )
  }

  case class SimpleHandler[R, E, I, O](
      handlers: Map[Method, I => ZIO[R, E, O]] = Map.empty[Method, I => ZIO[R, E, O]]
  ) {
    def withGet(handler: I => ZIO[R, E, O]): SimpleHandler[R, E, I, O] =
      copy(handlers = handlers + (Method.GET -> handler))

    def run(method: Method, input: I): ZIO[R, E, Option[O]] =
      handlers.get(method) match {
        case None    => ZIO.none
        case Some(h) => h(input).asSome
      }
  }

  def toZioRoutes[R, E](routes: simplerouter.Routes[SimpleHandler[R, E, Request, Response]]): zio.http.Routes[R, E] =
    routes match {
      case route @ simplerouter.Route(_, _) => zio.http.Routes(ToZioRoute.of(route.path)(route.handler))
      case RouteSeq(routes)                 =>
        routes.foldLeft[zio.http.Routes[R, E]](zio.http.Routes.empty)(_ ++ toZioRoutes(_))
      case other                            =>
        throw new IllegalArgumentException(s"unknown simplerouter.Routes subtype: ${other.getClass.getName}")
    }
}
