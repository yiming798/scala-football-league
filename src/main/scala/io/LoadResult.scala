package io
import validation.LeagueError

case class LoadResult[A](
                       validRecords: List[A],
                       errors: List[LeagueError]
                        )

