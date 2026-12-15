package it.unibo.tuprolog.argumentation.engine.vm

import it.unibo.tuprolog.argumentation.engine.MachineTesting
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

/** The result of findall/3 is a list or a partial one, as ISO has it: anything else is a type error, before the goal runs */
class FindallResultTest {
    private val machine = MachineTesting("p(1).\np(2).\n")

    @Test
    fun aListOrAPartialOne() {
        assertEquals("[1, 2]", machine.value("findall(X, p(X), L)", "L"))
        assertEquals("[2]", machine.value("findall(X, p(X), [1 | L])", "L"))
        assertTrue(machine.holds("findall(X, p(X), [_, _])"))
        assertFalse(machine.holds("findall(X, p(X), [_])"))
        assertTrue(machine.holds("findall(X, fail, [])"))
    }

    @Test
    fun anythingElseIsATypeError() {
        assertTrue(machine.holds("catch(findall(X, p(X), c), error(type_error(list, c), _), true)"))
        assertTrue(machine.holds("catch(findall(X, p(X), [1 | c]), error(type_error(list, [1 | c]), _), true)"))
        // (raised before the goal runs: no side effect of it)
        assertTrue(machine.holds("catch(findall(X, (p(X), assertz(seen)), 3), _, true), \\+ seen"))
    }
}
