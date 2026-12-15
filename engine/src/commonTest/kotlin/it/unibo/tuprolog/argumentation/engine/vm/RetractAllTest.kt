package it.unibo.tuprolog.argumentation.engine.vm

import it.unibo.tuprolog.argumentation.engine.MachineTesting
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

/** retractall/1 removes the dynamic clauses whose heads unify with its argument, those alone, and always succeeds */
class RetractAllTest {
    private val theory = ":- dynamic(d/1).\n:- dynamic(e/1).\nd(1).\nd(2).\nd(3).\ne(1).\n"

    // The value of L after [goal], on a solver of its own
    private fun list(goal: String): String? = MachineTesting(theory).value(goal, "L")

    @Test
    fun theMatchingClausesAreRemoved() {
        assertEquals("[]", list("retractall(d(_)), findall(X, d(X), L)"))
        assertEquals("[1, 3]", list("retractall(d(2)), findall(X, d(X), L)"))
        assertEquals("[1]", list("retractall(d(_)), findall(X, e(X), L)"))
    }

    @Test
    fun nothingMatching() {
        assertEquals("[1, 2, 3]", list("retractall(d(9)), findall(X, d(X), L)"))
        assertEquals("[]", list("retractall(f(_)), findall(X, f(X), L)"))
    }

    @Test
    fun clausesAssertedAndRules() {
        assertEquals("[0, 1, 3, 4]", list("assertz(d(4)), asserta(d(0)), retractall(d(2)), findall(X, d(X), L)"))
        assertEquals("[]", list("assertz((r(X) :- d(X))), retractall(r(_)), findall(X, r(X), L)"))
        // (a rule whose head unifies goes too, whatever its body: r(X) with r(9))
        assertEquals("[]", list("assertz((r(X) :- d(X))), retractall(r(9)), findall(X, r(X), L)"))
        assertEquals("[1, 2, 3]", list("assertz((r(X) :- d(X))), retractall(q(_)), findall(X, r(X), L)"))
    }

    @Test
    fun theClausesRemovedStayRemoved() {
        val machine = MachineTesting(theory)
        assertTrue(machine.holds("retractall(d(1))"))
        assertEquals("[2, 3]", machine.value("findall(X, d(X), L)", "L"))
        assertTrue(machine.holds("retractall(d(_)), assertz(d(5))"))
        assertEquals("[5]", machine.value("findall(X, d(X), L)", "L"))
    }

    // (the logical update view: a call running on the clauses sees them as they were when it was made)
    @Test
    fun aRunningCallSeesTheClausesItStartedWith() {
        assertEquals("[1, 2, 3]", list("findall(X, (d(X), retractall(d(_))), L)"))
    }
}
