package org.abs_models.backend.common;

import org.abs_models.backend.BackendTestDriver;
import org.junit.Assume;
import org.junit.Before;
import org.junit.Test;

/** Regression cases for the duration-first normal form discussed in #330. */
public class AwaitGuardTests extends SemanticTests {
    public AwaitGuardTests(BackendTestDriver driver) { super(driver); }

    @Before public void requireTimedAbs() { Assume.assumeTrue(driver.supportsTimedAbs()); }

    private void eval(String code) throws Exception {
        assertEvalTrue(code);
    }

    @Test public void mergeDurationIntervals() throws Exception {
        eval("{ Rat t = timeValue(now()); await duration(1,15) & duration(8,9); Bool testresult = timeValue(now()) - t >= 8 && timeValue(now()) - t <= 15; }");
    }
    @Test public void reversedDurationIntervals() throws Exception {
        eval("{ Rat t = timeValue(now()); await duration(8,9) & duration(1,15); Bool testresult = timeValue(now()) - t >= 8 && timeValue(now()) - t <= 15; }");
    }
    @Test public void mergeThreeDurations() throws Exception {
        eval("{ Rat t = timeValue(now()); await duration(2) & duration(5) & duration(3); Bool testresult = timeValue(now()) - t == 5; }");
    }
    @Test public void durationStartsBeforeLocalFuture() throws Exception {
        eval("""
            interface I { Unit waitFive(); }
            class C implements I { Unit waitFive() { await duration(5); } }
            { I o = new C(); Fut<Unit> f = o!waitFive();
              Rat t = timeValue(now()); await f? & duration(3);
              Bool testresult = timeValue(now()) - t == 5; }
            """);
    }
    @Test public void durationFutureAndBooleanTogether() throws Exception {
        eval("""
            interface I { Unit waitFive(); }
            class C implements I { Unit waitFive() { await duration(5); } }
            { I o = new C(); Fut<Unit> f = o!waitFive();
              Rat t = timeValue(now()); await True & f? & duration(3);
              Bool testresult = timeValue(now()) - t == 5; }
            """);
    }
    @Test public void durationSeveralFuturesAndBooleanTogether() throws Exception {
        eval("""
            interface I { Unit waitFive(); }
            class C implements I { Unit waitFive() { await duration(5); } }
            { I o = new C(); Fut<Unit> f = o!waitFive();
              Fut<Unit> g = o!waitFive(); Fut<Unit> h = o!waitFive();
              Rat t = timeValue(now()); await f? & True & g? & duration(3) & h?;
              Bool testresult = timeValue(now()) - t == 5; }
            """);
    }
    @Test public void capturesDurationBoundsBeforeSuspending() throws Exception {
        eval("""
            interface I { Unit change(); Bool check(); }
            class C implements I {
                Rat delay = 3;
                Unit change() { await duration(1); delay = 8; }
                Bool check() {
                    Rat t = timeValue(now());
                    await duration(2) & duration(delay);
                    return timeValue(now()) - t == 3;
                }
            }
            { I o = new C(); Fut<Unit> changed = o!change(); Fut<Bool> f = o!check();
              await f?; Bool testresult = f.get; }
            """);
    }
    @Test public void otherCogCanWakeInsideCombinedInterval() throws Exception {
        eval("""
            interface I { Unit ten(); }
            class C implements I { Unit ten() { await duration(10); } }
            { I o = new C(); Fut<Unit> f = o!ten(); Rat t = timeValue(now());
              await duration(1,15) & duration(8,9);
              Bool testresult = timeValue(now()) - t >= 8 && timeValue(now()) - t <= 15; }
            """);
    }
    @Test public void rationalDurationBounds() throws Exception {
        eval("{ Rat t = timeValue(now()); await duration(1/2,3/2) & duration(1,5/4); Bool testresult = timeValue(now()) - t >= 1 && timeValue(now()) - t <= 3/2; }");
    }
    @Test public void mutablePredicatesStayJointlyPolled() throws Exception {
        eval("""
            interface I { Unit change(); Bool check(); }
            class C implements I {
                Bool a = True; Bool b = False;
                Unit change() { await duration(1); a = False; b = True;
                                await duration(1); a = True; }
                Bool check() { await a & b; return a && b; }
            }
            { I o = new C(); Fut<Unit> changed = o!change(); Fut<Bool> f = o!check();
              await f?; Bool testresult = f.get; }
            """);
    }

    @Test public void boundExceptionOccursBeforeFirstSuspension() throws Exception {
        Assume.assumeTrue(driver.supportsExceptions());
        eval("""
            { Rat t = timeValue(now()); Bool caughtAtEntry = False;
              try { await duration(2) & duration(1/0); }
              catch { DivisionByZeroException => caughtAtEntry = timeValue(now()) == t; }
              Bool testresult = caughtAtEntry; }
            """);
    }
}
