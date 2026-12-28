package simplerouter

import zio.http.*
import zio.http.codec.{PathCodec, SegmentCodec}
import zio.{Chunk, ZIO}

object ZioHttpInterop {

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

  /** ZIO HTTP routes that answer as `routes` does: of the routes that match a request and have a handler for its
    * method, the first one answers. If there is none, the response is
    *   - 405 if a route matches but has no handler for the method,
    *   - 400 if only the query parameters keep a route from matching,
    *   - 404 otherwise.
    *
    * Requests with empty path segments are the exception, because ZIO HTTP does not keep those as segments. `/a//b` is
    * read as `/a/b`. `/a/` can reach a path that needs a parameter after `a` only if ZIO HTTP finds another of the
    * converted paths for it, such as `**`.
    *
    * There is one ZIO HTTP route for each distinct path, where paths that differ only in the types or query parameters
    * they declare are the same. It takes every standard method, whether or not there is a handler for it, and no
    * `Method.CUSTOM`.
    *
    * The result can be combined with other ZIO HTTP routes. Between them, ZIO HTTP's own rules decide which one gets a
    * request, and a route that gets it does not pass it on. So routes that share a path should be converted together,
    * and an ordinary ZIO HTTP route should not share a path with a converted one. Because the converted routes take
    * `HEAD`, a server with `generateHeadRoutes` on does not answer `HEAD` for the `GET` routes they are combined with.
    */
  def toZioRoutes[R, E](routes: simplerouter.Routes[SimpleHandler[R, E, Request, Response]]): zio.http.Routes[R, E] = {
    def inOrder[A](routes: simplerouter.Routes[A]): List[simplerouter.Route[?, A]] =
      routes match {
        case route @ simplerouter.Route(_, _) => List(route)
        case RouteSeq(routes)                 => routes.toList.flatMap(inOrder(_))
        case other                            =>
          throw new IllegalArgumentException(s"unknown simplerouter.Routes subtype: ${other.getClass.getName}")
      }

    val candidates = inOrder(routes)

    def respond(request: Request): ZIO[R, E, Response] = {
      val segments = request.path.segments.toList
      val location =
        Location(
          path = if (segments.nonEmpty && request.path.hasTrailingSlash) segments :+ "" else segments,
          query = request.url.queryParams.map.toList.flatMap { case (k, vs) => vs.map(v => k -> v) }
        )
      val matching = candidates.to(LazyList).flatMap(_.run.lift(location))

      def onlyQueryMismatches =
        candidates.exists { route =>
          route.path.parse(location).isEmpty && route.path.parse(location.copy(query = Nil)).isDefined
        }

      matching.flatMap(_.handlers.get(request.method)).headOption match {
        case Some(handle)                => handle(request)
        case None if matching.nonEmpty   => ZIO.succeed(Response.status(Status.MethodNotAllowed))
        case None if onlyQueryMismatches => ZIO.succeed(Response.status(Status.BadRequest))
        case None                        => ZIO.succeed(Response.status(Status.NotFound))
      }
    }

    // Says only which requests `path` could match. The text of a parameter is left for simple-router to parse.
    def pathCodec(path: simplerouter.Path[?], prefix: PathCodec[Unit] = PathCodec.empty): PathCodec[Unit] =
      path match {
        case simplerouter.Path.Segment.Empty                    => prefix
        case simplerouter.Path.Segment.All                      =>
          prefix / PathCodec.trailing.transform(_ => ())(_ => zio.http.Path.empty)
        case simplerouter.Path.Segment.Literal(component, next) =>
          // PathCodec.literal would split the component at slashes
          pathCodec(next, prefix / PathCodec.segment(SegmentCodec.literal(component)))
        case simplerouter.Path.Segment.Parameter(_, next)       =>
          pathCodec(next, prefix / PathCodec.string("_").transform(_ => ())(_ => ""))
        case simplerouter.Path.QueryParameter.Optional(_, next) => pathCodec(next, prefix)
        case simplerouter.Path.QueryParameter.Repeated(_, next) => pathCodec(next, prefix)
      }

    // ZIO HTTP may pick another route than simple-router would, so each one considers all the candidates
    zio.http.Routes.fromIterable(
      candidates
        .map(route => pathCodec(route.path))
        .distinctBy(_.segments)
        .map(codec => Method.ANY / codec -> handler((request: Request) => respond(request)))
    )
  }
}
