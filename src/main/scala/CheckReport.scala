/** Shared reporting for the stand-alone check programs: prints every outcome and a final summary. */
object CheckReport:
  type Check = (String, Boolean)
  type Group = (String, List[Check])

  def run(title: String, groups: List[Group]): Unit =
    groups.foreach(printGroup)
    val outcomes = groups.flatMap { case (_, checks) => checks.map { case (_, passed) => passed } }
    val failed = outcomes.count(passed => !passed)
    println(s"\n===== $title SUMMARY =====")
    println(s"Total:  ${outcomes.size}")
    println(s"Passed: ${outcomes.size - failed}")
    println(s"Failed: $failed")
    assert(failed == 0, s"$failed checks failed")

  private def printGroup(group: Group): Unit =
    val (heading, checks) = group
    println(s"\n===== $heading =====")
    checks.foreach { case (name, passed) =>
      println(s"[${if passed then "PASS" else "FAIL"}] $name")
    }
