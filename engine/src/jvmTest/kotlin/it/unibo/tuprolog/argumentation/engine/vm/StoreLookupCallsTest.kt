package it.unibo.tuprolog.argumentation.engine.vm

import it.unibo.tuprolog.argumentation.engine.natives.AbstractNativePrimitive
import it.unibo.tuprolog.argumentation.engine.natives.MachineCall
import it.unibo.tuprolog.argumentation.engine.natives.NativeCall
import it.unibo.tuprolog.argumentation.engine.solverWithTheory
import it.unibo.tuprolog.argumentation.engine.store.ClauseStore
import it.unibo.tuprolog.core.Struct
import it.unibo.tuprolog.core.parsing.parse
import it.unibo.tuprolog.solve.Signature
import it.unibo.tuprolog.solve.library.Library
import it.unibo.tuprolog.solve.library.Runtime
import kotlin.test.Test
import kotlin.test.assertEquals

/**
 * The lookup of a store keeps its call among the calls of the machine as long as its choice point lives, no longer: a cut
 * of the choice point, or its last retry, drops it
 */
class StoreLookupCallsTest {
    private val store = ClauseStore().also { s -> for (fact in listOf("s(1)", "s(2)", "s(3)")) s.assertA(Struct.parse(fact)) }

    private val lookup =
        object : AbstractNativePrimitive(Signature("lookup", 1)) {
            override fun call(call: NativeCall): Int = (call as MachineCall).storeGoal(call.arg(0), store, null)
        }

    // How many calls the machine holds
    private val calls =
        object : AbstractNativePrimitive(Signature("calls", 1)) {
            override fun call(call: NativeCall): Int =
                if (call.unify(call.arg(0), call.int((call as NativeFace).m.calls.size))) NativeCall.CONTINUE else NativeCall.FAIL
        }

    private val theory =
        """
        cut(0) :- !.
        cut(N) :- lookup(s(_)), !, N1 is N - 1, cut(N1).
        exhausted(0) :- !.
        exhausted(N) :- (lookup(s(X)), X > 5 ; true), !, N1 is N - 1, exhausted(N1).
        """.trimIndent()

    private fun value(goal: String): String? {
        val library = Library.of("test.lookup", primitives = mapOf(lookup.signature to lookup, calls.signature to calls))
        val solver = solverWithTheory(theory, Runtime.of(library))
        return solver
            .solve(Struct.parse(goal, solver.operators))
            .first()
            .takeIf { it.isYes }
            ?.substitution
            ?.getByName("D")
            ?.toString()
    }

    @Test
    fun aCutDropsTheCall() {
        assertEquals("0", value("calls(A), cut(1000), calls(B), D is B - A"))
    }

    @Test
    fun theLastRetryDropsTheCall() {
        assertEquals("0", value("calls(A), exhausted(1000), calls(B), D is B - A"))
    }

    @Test
    fun theCallIsThereForEachRetry() {
        // (the facts asserted last first, as assertA puts them)
        assertEquals("[3, 2, 1]", value("findall(X, lookup(s(X)), D)"))
    }
}
