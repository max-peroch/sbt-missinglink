package ch.epfl.scala.sbtmissinglink

import sbt.librarymanagement.ModuleID

/** The report text, for sample conflicts: what is listed, what is suggested for exclusion, and what is left out. */
class ConflictSummarySuite extends munit.FunSuite {

  import ConflictSummary.{Detail, Layout}

  private val netty = ModuleID("io.netty", "netty-common", "4.1")
  private val jcl = ModuleID("org.slf4j", "jcl-over-slf4j", "2.0")
  private val modules = Map("io.netty:netty-common:4.1" -> netty, "org.slf4j:jcl-over-slf4j:2.0" -> jcl)

  private def conflict(
      usedBy: String,
      category: String = "CLASS_NOT_FOUND",
      label: String = "REACHABLE",
      method: String = "run",
      line: Int = 12
  ): EngineConflict =
    EngineConflict(
      category = Category.parse(category),
      label = label,
      usedBy = usedBy,
      existsIn = "<unknown>",
      reason = "Class not found",
      describe = s"a.B#$method -> x.Gone",
      fromClass = "a.B",
      fromMethodName = method,
      fromMethodDescriptor = "(Ljava/lang/String;I[J)V",
      fromLineNumber = line,
      failing = label == "REACHABLE" || label == "REFLECTIVE",
      reportedByMissinglink = true
    )

  private val reachable = conflict("io.netty:netty-common:4.1")

  test("the classic layout is sbt-missinglink's: counts, the dependencies to exclude, the note, the pointer") {
    val lines = ConflictSummary.lines(List(reachable, conflict("io.netty:netty-common:4.1", "METHOD_SIGNATURE_NOT_FOUND")), modules, detail = Detail.Brief, layout = Layout.Classic)
    assertEquals(lines.head, "Missinglink summary: conflicts found in 1 dependency.")
    assert(lines.contains(" * 1 conflict references classes missing from the classpath"), lines.toString)
    assert(lines.contains(" * 1 conflict references members missing from classes already on your classpath"), lines.toString)
    assert(lines.contains("""      moduleFilter(organization = "io.netty", name = "netty-common")  // 1 missing class, 1 missing member"""), lines.toString)
    assert(lines.last.startsWith("Re-run with 'missinglinkVerbose := true'"), lines.toString)
  }

  test("the classic layout says what it cannot exclude: a conflict in the project's own code") {
    val own = conflict("project")
    val lines = ConflictSummary.lines(List(own), modules, detail = Detail.Brief, layout = Layout.Classic)
    assert(lines.contains("1 conflict originates in your own project and cannot be excluded this way."), lines.toString)
  }

  test("a dependency the project can reach is listed to be fixed, with its counts, and offered to be ignored") {
    val lines = ConflictSummary.lines(List(reachable), modules, detail = Detail.Brief, layout = Layout.Labelled)
    assert(lines.exists(_.startsWith("These can fail at run time")), lines.toString)
    assert(lines.exists(l => l.contains("""moduleFilter(organization = "io.netty", name = "netty-common")""") && l.endsWith("// 1 missing class, 0 missing members")), "it is offered to be ignored: " + lines)
  }

  private val snippet = "    <proj>/missinglinkIgnoreDestinationPackages ++= List("

  test("the packages the missing classes are in are offered to be ignored in the verbose report, in both layouts, with a subpackage merged into its parent; the brief one does not") {
    val conflicts = List("com.acme.util.Gone", "com.acme.Other", "org.zed.Gone").map(c => reachable.copy(targetClass = c))
    for (layout <- List(Layout.Classic, Layout.Labelled)) {
      assert(!ConflictSummary.lines(conflicts, modules, detail = Detail.Brief, layout = layout).contains(snippet), s"$layout")
      val lines = ConflictSummary.lines(conflicts, modules, detail = Detail.Verbose, layout = layout)
      val at = lines.indexOf(snippet)
      assertEquals(lines.slice(at, at + 4), List(snippet, """      IgnoredPackage("com.acme"),""", """      IgnoredPackage("org.zed")""", "    )"), s"$layout: $lines")
    }
  }

  test("no package is offered for a missing member, a class that is not known") {
    def offered(cs: List[EngineConflict]): Boolean = ConflictSummary.lines(cs, modules, detail = Detail.Verbose, layout = Layout.Labelled).exists(_.startsWith(snippet))
    assert(!offered(List(conflict("io.netty:netty-common:4.1", "METHOD_SIGNATURE_NOT_FOUND").copy(targetClass = "com.acme.Thing"))))
    assert(!offered(List(reachable)), "a class that is not known")
    assert(!offered(List(reachable.copy(targetClass = "com.acme.Gone"), reachable)), "one of two that is not known")
    assert(offered(List(reachable.copy(targetClass = "p5.Gone"))))
    assert(offered((1 to 20).toList.map(i => reachable.copy(targetClass = s"p$i.Gone"))), "however many")
  }

  test("the verb agrees with the count, in both layouts") {
    val member = conflict("io.netty:netty-common:4.1", "METHOD_SIGNATURE_NOT_FOUND")
    val one = ConflictSummary.lines(List(member), modules, detail = Detail.Brief, layout = Layout.Labelled)
    assert(one.contains(" * 1 conflict references members missing from classes already on your classpath"), one.toString)
    val two = ConflictSummary.lines(List(member, member.copy(fromClass = "b.B")), modules, detail = Detail.Brief, layout = Layout.Labelled)
    assert(two.contains(" * 2 conflicts reference members missing from classes already on your classpath"), two.toString)
  }

  test("a conflict in the project's own code is shown with where it is") {
    val lines = ConflictSummary.lines(List(conflict("project", method = "go", line = 40)), modules, detail = Detail.Brief, layout = Layout.Labelled)
    assert(lines.contains("1 conflict originates in your own project, which no exclusion can fix:"), lines.toString)
    assert(lines.contains("  - go(java.lang.String, int, long[]):40"), lines.toString)
  }

  test("the verbose layout says how reachable a conflict is only when it is less than reachable, and in the labelled layout only") {
    val labelled = ConflictSummary.lines(List(reachable), modules, detail = Detail.Verbose, layout = Layout.Labelled)
    assert(!labelled.exists(_.contains("Reachability")), labelled.toString)
    val reflective = ConflictSummary.lines(List(reachable.copy(label = "REFLECTIVE")), modules, detail = Detail.Verbose, layout = Layout.Labelled)
    assert(reflective.contains("      Reachability: reflective"), reflective.toString)
    val classic = ConflictSummary.lines(List(reachable.copy(label = "REFLECTIVE")), modules, detail = Detail.Verbose, layout = Layout.Classic)
    assert(!classic.exists(_.contains("Reachability")), classic.toString)
  }

  test("the verbose output says how the application reaches a conflict, by its shortest route; the brief output does not") {
    val long  = reachable.copy(route = List("app.Main.run", "lib.B.mid", "lib.A.go"))
    val short = reachable.copy(route = List("app.Main.run", "lib.A.go"))
    val verbose = ConflictSummary.lines(List(long, short), modules, detail = Detail.Verbose, layout = Layout.Labelled)
    val at      = verbose.indexOf("      Your code gets there through:")
    assert(at >= 0, verbose.toString)
    assertEquals(verbose.slice(at, at + 3), List("      Your code gets there through:", "        app.Main.run", "        lib.A.go"))
    val brief = ConflictSummary.lines(List(long), modules, detail = Detail.Brief, layout = Layout.Labelled)
    assert(!brief.exists(_.contains("gets there through")), brief.toString)
  }

  test("the conflicts RTA left latent are listed by where they are referenced, and said to be so") {
    val demoted = List(reachable.copy(describe = "a.B#run -> x.Gone.x"), reachable.copy(describe = "a.B#other -> x.Gone.y")).map(_.copy(label = "LATENT", failing = false, demotedByRta = true))
    val lines   = ConflictSummary.demotedLines(demoted)
    assertEquals(lines.head, "2 conflicts left latent by MethodRta that class hierarchy analysis reaches (nothing the walk can see builds the class that would reach them):")
    assertEquals(lines.tail, List("  a.B#other -> x.Gone.y", "  a.B#run -> x.Gone.x"))
    assertEquals(ConflictSummary.demotedLines(Nil), Nil)
  }

  // A member jcl-over-slf4j needs is missing from the class netty-common holds: netty-common was replaced by a version jcl-over-slf4j did not ask for.
  private val member = conflict("org.slf4j:jcl-over-slf4j:2.0", "METHOD_SIGNATURE_NOT_FOUND").copy(existsIn = "io.netty:netty-common:4.1")
  private val nettyEviction =
    Eviction("io.netty", "netty-common", "4.1", List(EvictedVersion("4.0", List("org.slf4j:jcl-over-slf4j", "b:two", "c:three", "d:four")), EvictedVersion("3.9", List("e:five"))))

  test("a missing member names the replaced version of the module that holds the class, if the dependency that needs it asked for that version, in both layouts") {
    for (layout <- List(Layout.Classic, Layout.Labelled)) {
      val lines = ConflictSummary.lines(List(member), modules, detail = Detail.Brief, layout = layout, evictions = List(nettyEviction))
      assert(lines.exists(_.startsWith("Versions that dependency resolution replaced")), s"$layout: $lines")
      assert(lines.contains("  - io.netty:netty-common: 4.0 (wanted by org.slf4j:jcl-over-slf4j, b:two, c:three, d:four) replaced by 4.1"), s"$layout: $lines")
      assert(!lines.exists(_.contains("3.9")), s"a version nobody involved asked for is left out: $lines")
    }
  }

  test("a missing class, whose holder is not known, names the replaced versions the dependency that needs it asked for") {
    val eviction = Eviction("com.google.guava", "guava", "31.1", List(EvictedVersion("16.0.1", List("org.slf4j:jcl-over-slf4j"))))
    val missing  = conflict("org.slf4j:jcl-over-slf4j:2.0")
    for (layout <- List(Layout.Classic, Layout.Labelled)) {
      val lines = ConflictSummary.lines(List(missing), modules, detail = Detail.Brief, layout = layout, evictions = List(eviction))
      assert(lines.contains("  - com.google.guava:guava: 16.0.1 (wanted by org.slf4j:jcl-over-slf4j) replaced by 31.1"), s"$layout: $lines")
    }
  }

  test("a replacement is not named when it cannot explain the conflict: another dependency asked for it, or the holder is another module") {
    val others = Eviction("org.other", "lib", "2", List(EvictedVersion("1", List("x:y"))))
    val lines  = ConflictSummary.lines(List(member), modules, detail = Detail.Brief, layout = Layout.Labelled, evictions = List(others))
    assert(!lines.exists(_.contains("replaced")), lines.toString)
    // The member is missing from netty-common, so a replaced guava that jcl-over-slf4j asked for is not the cause.
    val guava = Eviction("com.google.guava", "guava", "31.1", List(EvictedVersion("16.0.1", List("org.slf4j:jcl-over-slf4j"))))
    assert(!ConflictSummary.lines(List(member), modules, detail = Detail.Brief, layout = Layout.Labelled, evictions = List(guava)).exists(_.contains("replaced")))
    // The dependency that needs the class did not ask for the replaced version.
    val askedByOther = Eviction("io.netty", "netty-common", "4.1", List(EvictedVersion("4.0", List("b:two"))))
    assert(!ConflictSummary.lines(List(member), modules, detail = Detail.Brief, layout = Layout.Labelled, evictions = List(askedByOther)).exists(_.contains("replaced")))
  }

  test("a missing member in the project's own code names the replaced versions of the module that holds the class") {
    val own   = conflict("project", "METHOD_SIGNATURE_NOT_FOUND").copy(existsIn = "io.netty:netty-common:4.1")
    val lines = ConflictSummary.lines(List(own), modules, detail = Detail.Brief, layout = Layout.Labelled, evictions = List(nettyEviction))
    assert(lines.exists(_.startsWith("  - io.netty:netty-common: 3.9 (wanted by e:five); 4.0")), lines.toString)
  }

  test("the verbose breakdown lists artifacts and classes in sorted order") {
    val artifacts = List("f:art", "e:art", "d:art", "c:art", "b:art", "a:art")
    val conflicts = artifacts.map(a => conflict(a).copy(fromClass = s"x.${a.take(1)}"))
    val lines = ConflictSummary.lines(conflicts, modules, detail = Detail.Verbose, layout = Layout.Classic)
    assertEquals(lines.filter(_.startsWith("  In artifact: ")).map(_.stripPrefix("  In artifact: ")), artifacts.sorted)
    assertEquals(lines.filter(_.startsWith("    In class: ")).map(_.stripPrefix("    In class: ")), artifacts.sorted.map(a => s"x.${a.take(1)}"))
  }

  test("a category the plugin does not know is kept by name and described from it") {
    assertEquals(Category.parse("CLASS_NOT_FOUND"), Category.ClassNotFound)
    assertEquals(Category.parse("FIELD_NOT_FOUND"), Category.FieldNotFound)
    val other = conflict("io.netty:netty-common:4.1", category = "ABSTRACT_METHOD_NOT_IMPLEMENTED")
    assertEquals(other.category, Category.Other("ABSTRACT_METHOD_NOT_IMPLEMENTED"))
    assert(!other.isMissingClass && !other.isMissingMember)
    val lines = ConflictSummary.lines(List(other), modules, detail = Detail.Brief, layout = Layout.Classic)
    assert(lines.exists(_.contains("ABSTRACT METHOD NOT IMPLEMENTED")), lines.toString)
  }

  test("a method descriptor is shown as its parameter types") {
    assertEquals(ConflictSummary.prettyMethod("m", "([[Ljava/util/List;ZD)V"), "m(java.util.List[][], boolean, double)")
    assertEquals(ConflictSummary.prettyMethod("m", "()V"), "m()")
  }

  test("the labelled layout names the problem, where it is used and how the code gets there, without the arrow line; the classic one keeps its own") {
    val c         = reachable.copy(describe = "a.B#run -> x.Gone", reason = "Class not found: x.Gone", route = List("app.Main.run", "a.B.run"))
    val labelled = ConflictSummary.lines(List(c), modules, detail = Detail.Verbose, layout = Layout.Labelled)
    assert(!labelled.exists(_.contains("->")), labelled.toString)
    assert(labelled.contains("      Problem: Class not found: x.Gone"), labelled.toString)
    assert(labelled.contains("      Used in:") && !labelled.exists(_.contains("Referenced from")), labelled.toString)
    val classic = ConflictSummary.lines(List(c), modules, detail = Detail.Verbose, layout = Layout.Classic)
    assert(classic.contains("      a.B#run -> x.Gone") && classic.contains("      Referenced from:") && classic.contains("      Reached through:"), classic.toString)
  }

  test("a problem that does not name what it is about gets it from the conflict: a missing field is named without its class") {
    val field   = reachable.copy(describe = "a.B#run -> x.Owner.size", reason = "Field not found: size")
    val labelled = ConflictSummary.lines(List(field), modules, detail = Detail.Verbose, layout = Layout.Labelled)
    assert(labelled.contains("      Problem: Field not found: size (x.Owner.size)"), labelled.toString)
  }

  test("a step that reads the same twice in a route (a bridge method and what it bridges to) is one line, keeping the note that it was chosen among several") {
    val route = List("app.Main.run", "lib.P.step  (any implementation)", "lib.P.step", "lib.P.go", "lib.P.go", "lib.Q.go")
    assertEquals(ConflictSummary.withoutRepeats(route), List("app.Main.run", "lib.P.step  (any implementation)", "lib.P.go", "lib.Q.go"))
    assertEquals(ConflictSummary.withoutRepeats(List("a.B.f", "a.B.f  (any implementation)")), List("a.B.f  (any implementation)"))
    assertEquals(ConflictSummary.withoutRepeats(Nil), Nil)
  }

  test("the verbose breakdown is closed by the total and the summary, and the brief report opens with its summary") {
    val closing = List("1 conflict found!")
    val verbose = ConflictSummary.lines(List(reachable), modules, detail = Detail.Verbose, layout = Layout.Labelled, closing = closing)
    assert(!verbose.headOption.exists(_.startsWith("Missinglink summary")), verbose.toString)
    val at = verbose.indexOf("1 conflict found!")
    assert(at > 0 && verbose(at + 1) == "Missinglink summary:", verbose.toString)
    assert(verbose.drop(at + 2).headOption.exists(_.contains("missing from the classpath")), verbose.toString)
    val brief = ConflictSummary.lines(List(reachable), modules, detail = Detail.Brief, layout = Layout.Labelled, closing = closing)
    assert(brief.head == "Missinglink summary:" && !brief.contains("1 conflict found!"), brief.toString)
  }

  test("the summary says how many the package filters removed, and says nothing when they removed none") {
    val with3 = ConflictSummary.lines(List(reachable), modules, detail = Detail.Brief, layout = Layout.Labelled, filtered = 3)
    assertEquals(with3.take(3), List("Missinglink summary:", " * 1 conflict references classes missing from the classpath", " * 3 more were left out by the package filters"))
    val verbose = ConflictSummary.lines(List(reachable), modules, detail = Detail.Verbose, layout = Layout.Labelled, filtered = 3)
    assert(verbose.contains(" * 3 more were left out by the package filters"), verbose.toString)
    val none = ConflictSummary.lines(List(reachable), modules, detail = Detail.Brief, layout = Layout.Labelled)
    assert(!none.exists(_.contains("left out by the package filters")), none.toString)
  }

  test("what follows a call that could land in several methods is indented one level deeper, and a second choice one deeper again") {
    val route = List("app.Main.run", "lib.P.step  (any implementation)", "lib.Q.step", "lib.R.go  (any implementation)", "lib.S.go", "lib.T.go")
    assertEquals(
      ConflictSummary.nested(route),
      List(
        "        app.Main.run",
        "        lib.P.step  (any implementation)",
        "          lib.Q.step",
        "          lib.R.go  (any implementation)",
        "            lib.S.go",
        "            lib.T.go"
      )
    )
  }

  test("where a reference is used says the short name of the class, with the method and the line") {
    val c = reachable.copy(fromClass = "a.b.Holder", fromMethodName = "go", fromMethodDescriptor = "()V", fromLineNumber = 40)
    val labelled = ConflictSummary.lines(List(c), modules, detail = Detail.Verbose, layout = Layout.Labelled)
    assert(labelled.contains("        Holder.go():40"), labelled.toString)
    val classic = ConflictSummary.lines(List(c), modules, detail = Detail.Verbose, layout = Layout.Classic)
    assert(classic.contains("        go():40"), classic.toString)
  }

  test("a long package in a route is cut down to its first letters but for the last two segments, and a short one is left as it is") {
    assertEquals(
      ConflictSummary.abbreviated("software.aws.rds.jdbc.mysql.cj.protocol.a.NativeProtocol.connect"),
      "s.a.r.j.m.c.protocol.a.NativeProtocol.connect"
    )
    assertEquals(ConflictSummary.abbreviated("app.Main.run"), "app.Main.run")
    assertEquals(ConflictSummary.abbreviated("lib.sub.Main.run"), "lib.sub.Main.run")
    assertEquals(ConflictSummary.abbreviated("one.two.three.Main.run"), "o.two.three.Main.run")
    assertEquals(ConflictSummary.abbreviated("alpha.beta.gamma.delta.Main.run  (any implementation)"), "a.b.gamma.delta.Main.run  (any implementation)")
  }

  test("the package a whole route shares is cut down to its first letters in each step; a route that shares none has each package cut down but for its end") {
    val inside = List("alpha.beta.gamma.Start.go", "alpha.beta.gamma.sub.Mid.run  (any implementation)", "alpha.beta.gamma.sub.Impl.run", "alpha.beta.gamma.End.fail")
    assertEquals(
      ConflictSummary.shortened(inside),
      List("a.b.g.Start.go", "a.b.g.sub.Mid.run  (any implementation)", "a.b.g.sub.Impl.run", "a.b.g.End.fail")
    )
    val mixed = List("app.Main.run", "software.aws.rds.jdbc.mysql.cj.protocol.a.Native.connect")
    assertEquals(ConflictSummary.shortened(mixed), List("app.Main.run", "s.a.r.j.m.c.protocol.a.Native.connect"))
    assertEquals(ConflictSummary.shortened(List("a.b.Only.go")), List("a.b.Only.go"))
  }

  test("a shortened route needs no title to say what it is short for") {
    val c      = reachable.copy(route = List("lib.core.A.go", "lib.core.B.run"))
    val titles = ConflictSummary.lines(List(c), modules, detail = Detail.Verbose, layout = Layout.Labelled).filter(_.contains("gets there through"))
    assertEquals(titles, List("      Your code gets there through:"))
  }
}
