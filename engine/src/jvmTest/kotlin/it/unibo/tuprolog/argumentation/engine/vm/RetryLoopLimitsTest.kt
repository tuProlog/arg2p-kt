package it.unibo.tuprolog.argumentation.engine.vm

import it.unibo.tuprolog.argumentation.engine.solver.MachineSolutionStream
import it.unibo.tuprolog.argumentation.engine.solverWithTheory
import it.unibo.tuprolog.core.Struct
import it.unibo.tuprolog.core.parsing.parse
import it.unibo.tuprolog.solve.Solution
import it.unibo.tuprolog.solve.SolveOptions
import kotlin.concurrent.thread
import kotlin.test.Test
import kotlin.test.assertFalse
import kotlin.test.assertTrue
import kotlin.time.Duration.Companion.milliseconds

/**
 * A loop of retries of choice points that calls no goal (the instructions between the retries inline) stops all the
 * same: at the time limit, at a cancel of its solutions, at an interrupt of its thread
 */
class RetryLoopLimitsTest {
    private val loops = listOf("repeat, 1 > 2", "length(_, N), N < 0", "between(1, 1000000000, X), X < 0", "repeat, a == b")

    // The first solution of [goal] on a thread of its own, [stop] called on the thread and its stream once it runs:
    // null if the thread is still running after a while (left behind, a daemon)
    private fun firstStopped(
        goal: String,
        options: SolveOptions = SolveOptions.allLazily(),
        stop: (Thread, Sequence<Solution>) -> Unit = { _, _ -> },
    ): Solution? {
        val solver = solverWithTheory()
        val solutions = solver.solve(Struct.parse(goal, solver.operators), options)
        var first: Solution? = null
        val running =
            thread(isDaemon = true) {
                first = solutions.first()
            }
        Thread.sleep(200)
        stop(running, solutions)
        running.join(10_000)
        return if (running.isAlive) null else first
    }

    @Test
    fun theTimeLimit() {
        for (goal in loops) {
            val first = firstStopped(goal, SolveOptions.allLazilyWithTimeout(100.milliseconds))
            assertTrue(first?.isHalt == true, "$goal: $first")
        }
    }

    @Test
    fun aCancel() {
        for (goal in loops) {
            val first = firstStopped(goal) { _, solutions -> (solutions as MachineSolutionStream).cancel() }
            assertTrue(first?.isHalt == true, "$goal: $first")
        }
    }

    @Test
    fun anInterrupt() {
        for (goal in loops) {
            val first = firstStopped(goal) { running, _ -> running.interrupt() }
            assertTrue(first?.isHalt == true, "$goal: $first")
        }
    }

    @Test
    fun aLoopEndingInTimeIsNotStopped() {
        val first = firstStopped("between(1, 100000, X), X > 99999", SolveOptions.allLazilyWithTimeout(5000.milliseconds))
        assertFalse(first?.isHalt ?: true, "$first")
    }
}
