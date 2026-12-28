package simplerouter

import simplerouter.ZioHttpInterop.SimpleHandler
import simplerouter.syntax.*
import zio.*
import zio.http.{Method, Request, Response, Status, URL}
import zio.test.*

object ZioHttpInteropTests extends ZIOSpecDefault {
  private type Handler = SimpleHandler[Any, Nothing, Request, Response]

  private def respondTo(method: Method)(body: String): Handler =
    SimpleHandler(Map(method -> (_ => ZIO.succeed(Response.text(body)))))

  private def request(routes: Routes[Handler], method: Method, url: String): ZIO[Scope, Throwable, (Status, String)] =
    request(ZioHttpInterop.toZioRoutes(routes), method, url)

  private def request(routes: zio.http.Routes[Any, Nothing], method: Method, url: String) =
    for {
      decodedUrl <- ZIO.fromEither(URL.decode(url))
      response   <- routes.runZIO(Request(method = method, url = decodedUrl))
      body       <- response.body.asString
    } yield (response.status, body)

  override def spec: Spec[TestEnvironment & Scope, Any] =
    suite("ZioHttpInterop")(
      suite("locationToUrl")(
        test("a location with an empty segment inside its path is rejected, not turned into another location's URL") {
          val location = ("user" :/: Param[String] :/: "edit").construct("")
          for (exit <- ZIO.attempt(ZioHttpInterop.locationToUrl(location)).exit)
            yield assert(exit)(Assertion.fails(Assertion.isSubtype[IllegalArgumentException](Assertion.anything)))
        },
        test("the path's dots and leading empty segments are resolved, as Location.toUrl does") {
          val location = Location(List("", "a", "..", "b"))
          assertTrue(ZioHttpInterop.locationToUrl(location).encode == location.toUrl)
        },
        test("every value of a repeated query parameter is kept, including empty ones") {
          val location = Location(List("search"), List("tag" -> "a", "tag" -> "", "tag" -> "b"))
          assertTrue(ZioHttpInterop.locationToUrl(location).queryParams.getAll("tag") == Chunk("a", "", "b"))
        }
      ),
      suite("toZioRoutes")(
        test("a path that ends with a parameter passes the parameter's value to the handler") {
          val routes = "event" :/: Param[Long] >> { id => respondTo(Method.GET)(s"event $id") }
          for (response <- request(routes, Method.GET, "/event/7"))
            yield assertTrue(response == (Status.Ok, "event 7"))
        },
        test("of routes that differ only in a parameter's type, the first that can parse the segment answers") {
          val routes = ("item" :/: Param[Long] :/: "edit" >> { id => respondTo(Method.GET)(s"id $id") }) &
            ("item" :/: Param[String] :/: "edit" >> { name => respondTo(Method.GET)(s"name $name") })
          for {
            number <- request(routes, Method.GET, "/item/7/edit")
            word   <- request(routes, Method.GET, "/item/abc/edit")
          } yield assertTrue(number == (Status.Ok, "id 7"), word == (Status.Ok, "name abc"))
        },
        test("of routes with the same path and different methods, each answers its own method") {
          val routes = ("items" >> respondTo(Method.GET)("list")) & ("items" >> respondTo(Method.POST)("create"))
          for {
            get  <- request(routes, Method.GET, "/items")
            post <- request(routes, Method.POST, "/items")
          } yield assertTrue(get == (Status.Ok, "list"), post == (Status.Ok, "create"))
        },
        test("a path segment that its parameter cannot parse is not found") {
          val routes = "event" :/: Param[Long] >> { id => respondTo(Method.GET)(s"event $id") }
          for (response <- request(routes, Method.GET, "/event/junk"))
            yield assertTrue(response._1 == Status.NotFound)
        },
        test("of routes that differ only in a query parameter's type, the first that can parse the query answers") {
          val routes = ("search" :&: Param[Long]("by") >> { id => respondTo(Method.GET)(s"id $id") }) &
            ("search" :&: Param[String]("by") >> { name => respondTo(Method.GET)(s"name $name") })
          for {
            number <- request(routes, Method.GET, "/search?by=7")
            word   <- request(routes, Method.GET, "/search?by=abc")
          } yield assertTrue(number == (Status.Ok, "id Some(7)"), word == (Status.Ok, "name Some(abc)"))
        },
        test("a route with a parameter answers before a later route with a literal in the parameter's place") {
          val routes = ("item" :/: Param[String] :/: "edit" >> { name => respondTo(Method.GET)(s"name $name") }) &
            ("item" :/: "new" :/: "edit" >> respondTo(Method.GET)("new"))
          for (response <- request(routes, Method.GET, "/item/new/edit"))
            yield assertTrue(response == (Status.Ok, "name new"))
        },
        test("a route whose handler returns None does not match, so a later route can answer") {
          val route    = "item" :/: Param[Long] :/: "edit" >>*?
            { case (id, ()) if id > 100 => respondTo(Method.GET)("edit") }
          val catchAll = "item" :/: ** >> { segments => respondTo(Method.GET)(segments.mkString(",")) }
          for {
            alone     <- request(route, Method.GET, "/item/7/edit")
            withLater <- request(route & catchAll, Method.GET, "/item/7/edit")
          } yield assertTrue(alone._1 == Status.NotFound, withLater == (Status.Ok, "7,edit"))
        },
        test("a path does not match a URL that adds a trailing slash") {
          for (response <- request("items" >> respondTo(Method.GET)("list"), Method.GET, "/items/"))
            yield assertTrue(response._1 == Status.NotFound)
        },
        test("** holds an empty last segment for a trailing slash") {
          val routes = "files" :/: ** >> { segments => respondTo(Method.GET)(segments.mkString(",")) }
          for (response <- request(routes, Method.GET, "/files/a/"))
            yield assertTrue(response == (Status.Ok, "a,"))
        },
        test("a literal that contains a slash matches one encoded segment, not two segments") {
          val routes = Path("a/b") >> respondTo(Method.GET)("one segment")
          for {
            oneSegment  <- request(routes, Method.GET, "/a%2Fb")
            twoSegments <- request(routes, Method.GET, "/a/b")
          } yield assertTrue(oneSegment == (Status.Ok, "one segment"), twoSegments._1 == Status.NotFound)
        },
        test("a method that no matching route handles is not allowed") {
          for (response <- request("items" >> respondTo(Method.GET)("list"), Method.POST, "/items"))
            yield assertTrue(response._1 == Status.MethodNotAllowed)
        },
        test("a query that its parameter cannot parse is a bad request, unless another route matches") {
          val route    = "search" :&: Param[Long]("by") >> { id => respondTo(Method.GET)(s"id $id") }
          val catchAll = ** >> { segments => respondTo(Method.GET)(segments.mkString(",")) }
          for {
            alone     <- request(route, Method.GET, "/search?by=abc")
            withLater <- request(route & catchAll, Method.GET, "/search?by=abc")
          } yield assertTrue(alone._1 == Status.BadRequest, withLater == (Status.Ok, "search"))
        },
        test("the route that answers is the one simple-router picks") {
          def prepend[A](segment: String, next: Path[A]): Path[?] =
            segment match {
              case "{long}"   => Path.Segment.Parameter(Param[Long], next)
              case "{string}" => Path.Segment.Parameter(Param[String], next)
              case literal    => Path.Segment.Literal(literal, next)
            }

          def pathOf(segments: List[String]): Path[?] =
            segments match {
              case Nil             => Path.empty
              case "**" :: _       => **
              case segment :: rest => prepend(segment, pathOf(rest))
            }

          // Answers with the route's position and what its path holds
          def routeOf[A](path: Path[A], index: Int): Route[A, Handler] =
            Route(path, (value: A) => Some(respondTo(Method.GET)(s"$index: $value")))

          val genRoutes =
            Gen
              .listOfBounded(1, 4)(Gen.listOfBounded(0, 3)(Gen.elements("a", "b", "{long}", "{string}", "**")))
              .map(paths =>
                RouteSeq(paths.zipWithIndex.map { case (segments, index) => routeOf(pathOf(segments), index) })
              )

          check(genRoutes, Gen.listOfBounded(0, 3)(Gen.elements("a", "b", "7"))) { (routes, segments) =>
            val expected = routes.run.lift(Location(segments))
            for {
              expectedBody <- ZIO.foreach(expected)(_.handlers(Method.GET)(Request()).flatMap(_.body.asString))
              response     <- request(routes, Method.GET, segments.mkString("/", "/", ""))
            } yield assertTrue(response == expectedBody.fold((Status.NotFound: Status, ""))(body => (Status.Ok, body)))
          }
        },
        test("separately converted routes and native ones can be joined in any order, each answering its own paths") {
          val edit   =
            ZioHttpInterop.toZioRoutes("item" :/: Param[Long] :/: "edit" >>
              { id => respondTo(Method.GET)(s"edit $id") })
          val view   =
            ZioHttpInterop.toZioRoutes("item" :/: Param[String] :/: "view" >>
              { s => respondTo(Method.GET)(s"view $s") })
          val native = zio.http.Routes(Method.GET / "health" -> zio.http.handler(Response.text("healthy")))
          for {
            results <- ZIO.foreach(List(edit, view, native).permutations.toList) { parts =>
                         val joined = parts.reduce(_ ++ _)
                         ZIO.foreach(List("/item/7/edit", "/item/7/view", "/health"))(request(joined, Method.GET, _))
                       }
          } yield assertTrue(
            results.forall(_ == List((Status.Ok, "edit 7"), (Status.Ok, "view 7"), (Status.Ok, "healthy")))
          )
        }
      )
    )
}
