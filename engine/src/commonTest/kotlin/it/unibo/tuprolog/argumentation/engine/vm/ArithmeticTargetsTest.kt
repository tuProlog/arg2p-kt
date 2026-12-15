package it.unibo.tuprolog.argumentation.engine.vm

import it.unibo.tuprolog.argumentation.engine.MachineTesting
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

/**
 * The target of is/2 the machine computes the value of: a variable the clause names once takes any value, a constant
 * one compares with it, small or large
 */
class ArithmeticTargetsTest {
    private val machine =
        MachineTesting(
            """
            times(N) :- _ is N * 2.
            named(N) :- X is N * 2.
            minus(N) :- _ is N - 1.
            quotient(N) :- _ is N // 2.
            modulo(N) :- _ is N mod 2.
            negated(N) :- _ is -N.
            bare(N) :- _ is N.
            constant :- _ is 2 + 3.
            plus(N) :- _ is N + 1.
            two(N, M) :- _ is N * M, M > 0.
            inside(N, R) :- (_ is N * 2 -> R = yes ; R = no).
            large(N) :- 268435456 is N * 2.
            larger(N) :- 100000000000 is N * 2.
            small(N) :- 6 is N * 2.
            """.trimIndent(),
        )

    @Test
    fun aTargetNamedOnceTakesAnyValue() {
        for (goal in listOf(
            "times(3)",
            "named(3)",
            "minus(3)",
            "quotient(3)",
            "modulo(3)",
            "negated(3)",
            "bare(3)",
            "constant",
            "plus(3)",
            "plus(268435456)",
            "plus(100000000000)",
            "times(268435456)",
            "two(3, 4)",
        )) {
            assertTrue(machine.holds(goal), goal)
        }
        assertEquals("yes", machine.value("inside(3, R)", "R"))
    }

    @Test
    fun aConstantTargetComparesWithTheValue() {
        assertTrue(machine.holds("small(3)"))
        assertFalse(machine.holds("small(4)"))
        assertTrue(machine.holds("large(134217728)"))
        assertFalse(machine.holds("large(1)"))
        assertTrue(machine.holds("larger(50000000000)"))
        assertFalse(machine.holds("larger(1)"))
    }
}
