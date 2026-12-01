package ch.epfl.scala.sbtmissinglink

import sbt.ModuleID

/**
 * The text of the report, as lines: pure, so it can be tested. Two layouts.
 *
 * The classic one is sbt-missinglink's own (the conflicts, then the dependencies to exclude), used when every conflict counts, as at class precision.
 *
 * The labelled one is for method precision, where the call graph says which conflicts the project can hit: the ones it can reach (they fail the
 * build) are listed apart from the ones it cannot, and only dependencies whose conflicts are all unreachable are suggested for exclusion, because
 * excluding one the project can hit would hide a break.
 */
private[sbtmissinglink] object ConflictSummary {

  /** Which of the two layouts to print. */
  sealed abstract class Layout
  object Layout {
    case object Classic extends Layout
    case object Labelled extends Layout
  }

  /** How much of the report to print: the summary, or the full per-class breakdown. */
  sealed abstract class Detail
  object Detail {
    case object Brief   extends Detail
    case object Verbose extends Detail
  }

  private val UnknownEntry = "<unknown>"

  /** A dependency's conflicts, by what they are. */
  private final case class Counts(classes: Int, members: Int, others: Int) {
    def total: Int = classes + members + others
  }

  private def noun(count: Int): String = if (count == 1) "conflict" else "conflicts"

  private def referenceVerb(count: Int): String = if (count == 1) "references" else "reference"

  private def classCount(n: Int): String = s"$n missing ${if (n == 1) "class" else "classes"}"
  private def memberCount(n: Int): String = s"$n missing ${if (n == 1) "member" else "members"}"

  private def moduleKey(m: ModuleID): (String, String) = (m.organization, m.name)

  /** Each dependency that holds conflicts, with what they are, the most missing classes first. */
  private def byModule(conflicts: List[EngineConflict], modules: Map[String, ModuleID]): List[((String, String), Counts)] =
    conflicts
      .flatMap(c => modules.get(c.usedBy).map(m => moduleKey(m) -> c))
      .groupBy(_._1)
      .map { case (key, grouped) =>
        val cs = grouped.map(_._2)
        key -> Counts(cs.count(_.isMissingClass), cs.count(_.isMissingMember), cs.count(c => !c.isMissingClass && !c.isMissingMember))
      }
      .toList
      .sortBy { case ((org, name), counts) => (-counts.classes, -counts.members, org, name) }

  /** The `missinglinkExcludedDependencies` snippet, each line saying why with `comment`. */
  private def exclusionSnippet(modules: List[((String, String), Counts)], comment: ((String, String), Counts) => String): List[String] =
    {
      val last = modules.size - 1
      List("    <proj>/missinglinkExcludedDependencies ++= List(") ++
        modules.iterator.zipWithIndex.map { case (((org, name), counts), index) =>
          val comma = if (index == last) "" else ","
          s"""      moduleFilter(organization = "$org", name = "$name")$comma  // ${comment((org, name), counts)}"""
        }.toList ++
        List("    )")
    }

  /** The most packages worth offering to ignore: more is a list nobody should paste without reading the report. */
  private val PackagesOffered = 5

  /** The packages the missing classes are in, a subpackage left out when its parent is listed, sorted. None if a missing class has no package the report can
    * name (its class is unknown, or in the default package): a snippet for some of them would look like the answer for all of them.
    */
  private[sbtmissinglink] def missingPackages(conflicts: List[EngineConflict]): List[String] = {
    val packages = conflicts.filter(_.isMissingClass).map(c => packageOf(c.targetClass))
    if (packages.contains(None)) Nil
    else {
      val named = packages.flatten.distinct
      named.filterNot(p => named.exists(parent => parent != p && p.startsWith(parent + "."))).sorted
    }
  }

  private def packageOf(className: String): Option[String] = {
    val dot = className.lastIndexOf('.')
    if (dot > 0) Some(className.substring(0, dot)) else None
  }

  /** The `missinglinkIgnoreDestinationPackages` snippet for the packages the missing classes are in; nothing if there are none, or too many to offer. */
  private def packageIgnoreSnippet(conflicts: List[EngineConflict]): List[String] = {
    val packages = missingPackages(conflicts)
    if (packages.isEmpty || packages.size > PackagesOffered) Nil
    else
      List(
        "Or, if you don't use the features that need these classes, ignore their packages:",
        "    <proj>/missinglinkIgnoreDestinationPackages ++= List(" + packages.map(p => s"""IgnoredPackage("$p")""").mkString(", ") + ")"
      )
  }

  private def classicComment(counts: Counts): String = s"${classCount(counts.classes)}, ${memberCount(counts.members)}"

  private def categoryDesc(category: Category): String = category match {
    case Category.ClassNotFound  => "Class being called not found"
    case Category.MethodNotFound => "Method being called not found"
    case other                   => other.name.replace('_', ' ')
  }

  /** `foo(java.lang.String, int)` from a method name and its descriptor. */
  private[sbtmissinglink] def prettyMethod(name: String, descriptor: String): String =
    s"$name(${parameterTypes(descriptor).mkString(", ")})"

  private def parameterTypes(descriptor: String): List[String] = {
    val end = descriptor.indexOf(')')

    def primitive(c: Char): String = c match {
      case 'B'   => "byte"
      case 'C'   => "char"
      case 'D'   => "double"
      case 'F'   => "float"
      case 'I'   => "int"
      case 'J'   => "long"
      case 'S'   => "short"
      case 'Z'   => "boolean"
      case other => other.toString
    }

    @scala.annotation.tailrec
    def from(i: Int, acc: List[String]): List[String] =
      if (i >= end) acc.reverse
      else {
        val dimensions = descriptor.indexWhere(_ != '[', i) - i
        val start = i + dimensions
        val (base, next) = descriptor.charAt(start) match {
          case 'L' =>
            val semicolon = descriptor.indexOf(';', start)
            (descriptor.substring(start + 1, semicolon).replace('/', '.'), semicolon + 1)
          case c => (primitive(c), start + 1)
        }
        from(next, (base + ("[]" * dimensions)) :: acc)
      }

    if (end < 0) Nil else from(1, Nil)
  }

  /** The method and line that hold a reference, with the short name of its class (the full one is on the line above it in the report). */
  private def usedIn(c: EngineConflict): String = c.fromClass.substring(c.fromClass.lastIndexOf('.') + 1) + "." + callSite(c)

  private def callSite(c: EngineConflict): String =
    prettyMethod(c.fromMethodName, c.fromMethodDescriptor) + (if (c.fromLineNumber != 0) ":" + c.fromLineNumber else "")

  /** The conflicts RTA left latent that class hierarchy analysis reaches, by where they are referenced: they do not fail the build, and a class built some
    * way the walk cannot see would bring them back.
    */
  def demotedLines(demoted: List[EngineConflict]): List[String] =
    if (demoted.isEmpty) Nil
    else {
      val pronoun = if (demoted.size == 1) "it" else "them"
      val header =
        s"${demoted.size} ${noun(demoted.size)} left latent by MethodRta that class hierarchy analysis reaches (nothing the walk can see builds the class that would reach $pronoun):"
      val sites = demoted.map(c => "  " + c.describe).distinct.sorted
      List(header) ++ sites.take(DemotedShown) ++ (if (sites.size > DemotedShown) List("  ...") else Nil)
    }

  private val DemotedShown = 10

  private val verbosePointer =
    "Re-run with 'missinglinkVerbose := true' to see the full per-class breakdown."

  /** How the application reaches the conflicts that fail: the shortest of their routes, the methods from the application to the one holding the reference. A
    * call that could land in several methods is marked, and what follows it is indented one level, so that the route reads as a choice made there.
    */
  private def routeLines(conflicts: List[EngineConflict], header: String): List[String] =
    conflicts.map(_.route).filter(_.nonEmpty).sortBy(_.size).headOption.fold(List.empty[String])(route => ("      " + header) +: nested(shortened(withoutRepeats(route))))

  private val Choice = "  (any implementation)"

  private def isChoice(step: String): Boolean = step.contains(Choice)

  /** The step without the note that says it is a choice. */
  private def withoutChoice(step: String): String = step.indexOf(Choice) match {
    case -1 => step
    case at => step.substring(0, at)
  }

  /** The steps, each indented by the choices before it: a step that is a choice (see `RouteStep.alternatives`) is at its own level, and the steps after it go
    * one deeper.
    */
  private[sbtmissinglink] def nested(route: List[String]): List[String] =
    route
      .foldLeft((List.empty[String], 0)) { case ((acc, depth), step) =>
        ((" " * (8 + 2 * depth) + step) :: acc, if (isChoice(step)) depth + 1 else depth)
      }
      ._1
      .reverse

  /** A step split into its package, its class and method (the last two segments), and the note after it that says it is a choice. */
  private def parts(step: String): (List[String], List[String], String) = {
    val named   = withoutChoice(step)
    val suffix  = step.substring(named.length)
    val segment = named.split('.').toList
    (segment.dropRight(2), segment.takeRight(2), suffix)
  }

  @scala.annotation.tailrec
  private def commonPrefix(a: List[String], b: List[String], acc: List[String] = Nil): List[String] = (a, b) match {
    case (x :: xs, y :: ys) if x == y => commonPrefix(xs, ys, x :: acc)
    case _                            => acc.reverse
  }

  private val SharedSegmentsNeeded = 2

  /** The steps as short as they read: the package the whole route shares (when it is at least two segments) is cut down to its first letters in each step
    * (`s.a.r.j.m.s.c.m.c` for `software.aws.rds.jdbc.mysql.shading.com.mysql.cj`), and what follows it is left whole, since that is what tells the steps
    * apart. A route with no such package has each step's package cut down but for its last two segments. The report has the full class on the line above.
    */
  private[sbtmissinglink] def shortened(route: List[String]): List[String] = {
    val split    = route.map(parts)
    val packages = split.map(_._1)
    val shared   = if (packages.size < 2) Nil else packages.reduce(commonPrefix(_, _))
    if (shared.length >= SharedSegmentsNeeded)
      split.map { case (pkg, name, suffix) =>
        (shared.map(_.take(1)) ::: pkg.drop(shared.length) ::: name).mkString(".") + suffix
      }
    else route.map(abbreviated)
  }

  private val PackageSegmentsKept = 2

  /** A step as `pkg.Class.method`, with the package cut down to its first letters but for its last two segments (`s.a.r.j.m.c.protocol.a`). */
  private[sbtmissinglink] def abbreviated(step: String): String = {
    val (pkg, name, suffix) = parts(step)
    if (pkg.length <= PackageSegmentsKept) step
    else {
      val (cut, kept) = pkg.splitAt(pkg.length - PackageSegmentsKept)
      (cut.map(_.take(1)) ::: kept ::: name).mkString(".") + suffix
    }
  }

  /** A step is named by its class and method, so a bridge method and the method it bridges to (an overload the compiler made for a generic signature) read as
    * the same step twice: one line, the one that says it is a choice when either does.
    */
  private[sbtmissinglink] def withoutRepeats(route: List[String]): List[String] = {
    route.foldLeft(List.empty[String]) {
      case (last :: before, step) if withoutChoice(last) == withoutChoice(step) => (if (isChoice(step)) step else last) :: before
      case (acc, step)                                        => step :: acc
    }.reverse
  }

  /** What is wrong, and with what: the reason, and the thing it is about when the reason does not name it (a missing field is named without its class). */
  private def problemLine(describe: String, reason: String): String = {
    val target = describe.indexOf(" -> ") match {
      case -1 => ""
      case at => describe.substring(at + 4)
    }
    "      Problem: " + (if (target.isEmpty || reason.contains(target)) reason else s"$reason ($target)")
  }

  private def verboseLines(conflicts: List[EngineConflict], layout: Layout): List[String] =
    conflicts.groupBy(_.category).toList.sortBy(_._1.name).flatMap { case (category, inCategory) =>
      List("", "Category: " + categoryDesc(category)) ++
        inCategory.groupBy(_.usedBy).toList.sortBy(_._1).flatMap { case (artifact, inArtifact) =>
          ("  In artifact: " + artifact) +: inArtifact.groupBy(_.fromClass).toList.sortBy(_._1).flatMap { case (className, inClass) =>
            ("    In class: " + className) +: inClass.groupBy(c => (c.describe, c.reason, c.existsIn, c.label)).toList.sortBy(_._1).flatMap {
              case ((describe, reason, existsIn, label), sameProblem) =>
                (layout match {
                  case Layout.Classic =>
                    List("      " + describe, "      Problem: " + reason) ++
                      (if (existsIn != UnknownEntry) List("      Found in: " + existsIn) else Nil) ++
                      List("      Referenced from:") ++
                      sameProblem.map(callSite).distinct.sorted.map("        " + _) ++
                      routeLines(sameProblem, "Reached through:")
                  case Layout.Labelled =>
                    List(problemLine(describe, reason)) ++
                      // The summary already says these are conflicts the code can reach: only a label that says less than that is worth a line.
                      (if (label != "REACHABLE") List("      Reachability: " + label.toLowerCase) else Nil) ++
                      (if (existsIn != UnknownEntry) List("      Found in: " + existsIn) else Nil) ++
                      List("      Used in:") ++
                      sameProblem.map(usedIn).distinct.sorted.map("        " + _) ++
                      routeLines(sameProblem, "Your code gets there through:")
                }) ++
                  List("      --------")
            }
          }
        }
    }

  /**
   * The report: `shown` are the conflicts that fail the build, `modules` the dependencies the entries came from. The verbose breakdown can run long, so its
   * summary closes it, after `closing`; the brief report opens with its summary. `filtered` is how many conflicts the package filters removed.
   */
  def lines(
      shown: List[EngineConflict],
      modules: Map[String, ModuleID],
      detail: Detail,
      layout: Layout,
      evictions: List[Eviction] = Nil,
      closing: List[String] = Nil,
      filtered: Int = 0
  ): List[String] =
    layout match {
      case Layout.Labelled => labelledLines(shown, modules, detail, evictions, closing, filtered)
      case Layout.Classic  => classicLines(shown, modules, detail, evictions)
    }

  private val RequestersShown = 3

  /** Dependency resolution may be what broke them: the dependency that makes a failing reference asked for a version that was replaced. Only an eviction that
    * can explain a conflict is named, and only the replaced versions that dependency asked for:
    *  - when the module that holds the class is known (a missing member), the replaced module must be that one;
    *  - when it is not (a missing class), any module that dependency asked for in a replaced version may be where the class went;
    *  - a conflict in the project's own code has no dependency that asked, so it names the replaced versions of the module that holds the class, if known.
    */
  private def evictionNote(conflicts: List[EngineConflict], modules: Map[String, ModuleID], evictions: List[Eviction]): List[String] = {
    def name(m: ModuleID): String = s"${m.organization}:${m.name}"
    val causes: List[(Eviction, EvictedVersion)] = conflicts.flatMap { c =>
      val user   = modules.get(c.usedBy).map(name)
      val holder = modules.get(c.existsIn).map(moduleKey)
      evictions.flatMap { e =>
        val holds = holder.forall(_ == (e.organization, e.name))
        val asked = e.evicted.filter(v => user.fold(holder.isDefined)(v.requestedBy.contains))
        if (holds) asked.map(e -> _) else Nil
      }
    }
    val relevant = causes.groupBy(_._1).toList.sortBy { case (e, _) => (e.organization, e.name) }
    if (relevant.isEmpty) Nil
    else
      "Versions that dependency resolution replaced, which may be what broke these (see `show <proj>/evicted`):" +:
        relevant.map { case (e, pairs) =>
          val wanted = pairs.map(_._2).distinct.sortBy(_.version).map { v =>
            val who = v.requestedBy.take(RequestersShown).mkString(", ") + (if (v.requestedBy.size > RequestersShown) ", ..." else "")
            s"${v.version} (wanted by $who)"
          }
          s"  - ${e.organization}:${e.name}: ${wanted.mkString("; ")} replaced by ${e.selected}"
        }
  }

  /** How many of the conflicts are a missing class, a missing member, or another kind of link: the recap that closes the output. */
  def kindLines(conflicts: List[EngineConflict]): List[String] = {
    val classes = conflicts.count(_.isMissingClass)
    val members = conflicts.count(_.isMissingMember)
    val others = conflicts.filterNot(c => c.isMissingClass || c.isMissingMember)
    List(
      if (classes > 0) Some(s" * $classes ${noun(classes)} ${referenceVerb(classes)} classes missing from the classpath") else None,
      if (members > 0) Some(s" * $members ${noun(members)} ${referenceVerb(members)} members missing from classes already on your classpath") else None,
      if (others.nonEmpty) Some(s" * ${others.size} ${noun(others.size)} of other kinds " + others.map(c => categoryDesc(c.category)).distinct.sorted.mkString("(", ", ", ")")) else None
    ).flatten
  }

  // ---- sbt-missinglink's own layout ----

  private def classicLines(conflicts: List[EngineConflict], modules: Map[String, ModuleID], detail: Detail, evictions: List[Eviction]): List[String] = {
    val perModule = byModule(conflicts, modules)
    val header =
      if (perModule.isEmpty) "Missinglink summary: conflicts found."
      else
        s"Missinglink summary: conflicts found in ${perModule.size} " +
          s"${if (perModule.size == 1) "dependency" else "dependencies"}."

    header +: (if (detail == Detail.Verbose) verboseLines(conflicts, Layout.Classic) ++ evictionNote(conflicts, modules, evictions) else classicBrief(conflicts, perModule, modules, evictions))
  }

  private def classicBrief(conflicts: List[EngineConflict], perModule: List[((String, String), Counts)], modules: Map[String, ModuleID], evictions: List[Eviction]): List[String] = {
    val exclusions =
      if (perModule.isEmpty) Nil
      else "Exclude the dependencies that reference them:" +: exclusionSnippet(perModule, (_, counts) => classicComment(counts))

    kindLines(conflicts) ++ exclusions ++ packageIgnoreSnippet(conflicts) ++ projectLocalNote(conflicts, modules) ++ evictionNote(conflicts, modules, evictions) :+ verbosePointer
  }

  private def projectLocalNote(conflicts: List[EngineConflict], modules: Map[String, ModuleID]): List[String] = {
    val local = conflicts.count(c => !modules.contains(c.usedBy))
    if (local == 0) Nil
    else {
      val verb = if (local == 1) "originates" else "originate"
      List(s"$local ${noun(local)} $verb in your own project and cannot be excluded this way.")
    }
  }

  // ---- the layout for method precision ----

  private def labelledLines(
      shown: List[EngineConflict],
      modules: Map[String, ModuleID],
      detail: Detail,
      evictions: List[Eviction],
      closing: List[String],
      filtered: Int
  ): List[String] = {
    // The label, what kinds of conflict there are, and what the package filters took out: the count is said by the line that ends the report.
    val removed = if (filtered > 0) List(s" * $filtered more ${if (filtered == 1) "was" else "were"} left out by the package filters") else Nil
    if (detail == Detail.Verbose) verboseLines(shown, Layout.Labelled) ++ closing ++ List(SummaryLabel) ++ kindLines(shown) ++ removed ++ evictionNote(shown, modules, evictions)
    else {
      val detail = if (shown.nonEmpty) reachableSection(shown, modules, removed) else Nil
      List(SummaryLabel) ++ detail ++ evictionNote(shown, modules, evictions) ++ List(verbosePointer)
    }
  }

  private val SummaryLabel = "Missinglink summary:"

  /** What the project can hit: what is broken, in which dependencies, and what to do about it. */
  private def reachableSection(shown: List[EngineConflict], modules: Map[String, ModuleID], removed: List[String]): List[String] = {
    val perModule = byModule(shown, modules)

    kindLines(shown) ++ removed ++
      (if (perModule.isEmpty) Nil
       else
         "These can fail at run time: align the versions of the dependencies below (see `show <proj>/evicted`), fix the code that calls into them, or ignore them:" +:
           exclusionSnippet(perModule, (_, counts) => classicComment(counts) + (if (counts.others > 0) s", ${counts.others} other" else ""))) ++
      packageIgnoreSnippet(shown) ++
      projectLocalSites(shown, modules)
  }

  private val LocalSitesShown = 5

  /** Conflicts in the project's own code that it can reach, with where they are: they cannot be fixed by excluding a dependency. */
  private def projectLocalSites(shown: List[EngineConflict], modules: Map[String, ModuleID]): List[String] = {
    val local = shown.filterNot(c => modules.contains(c.usedBy))
    if (local.isEmpty) Nil
    else {
      val sites = local.map(callSite).distinct.sorted
      val verb = if (local.size == 1) "originates" else "originate"
      val more = if (sites.size > LocalSitesShown) List(s"  ... and ${sites.size - LocalSitesShown} more places") else Nil
      List(s"${local.size} ${noun(local.size)} $verb in your own project, which no exclusion can fix:") ++ sites.take(LocalSitesShown).map("  - " + _) ++ more
    }
  }
}
