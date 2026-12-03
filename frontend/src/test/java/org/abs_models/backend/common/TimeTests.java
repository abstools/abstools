/**
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved.
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.common;

import java.io.File;

import org.abs_models.backend.BackendTestDriver;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedClass;
import org.junit.jupiter.params.provider.MethodSource;

@ParameterizedClass(name = "{0}")
@MethodSource("org.abs_models.backend.common.SemanticTests#drivers")
public class TimeTests extends SemanticTests {
    public TimeTests(BackendTestDriver d) {
        super(d);
    }

    @Test
    public void ticket258() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue("{ Bool testresult = True; await duration(1,1); }");
        assertEvalTrue("{ Bool testresult = True; await duration(1); }");
    }

    @Test
    public void duration1() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue("{ Bool testresult = True; duration(1,1); }");
        assertEvalTrue("{ Bool testresult = True; duration(1); }");
    }

    @Test
    public void costStmtBug160() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/bug160.abs"));
    }

    @Test
    public void deadline1() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/deadline1.abs"));
    }

    @Test
    public void deadline1_1arg() throws Exception {
        // Same as `deadline1` but with 1-argument `duration`
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/deadline1_1arg.abs"));
    }

    @Test
    public void scheduler_deadline() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs() && driver.supportsCustomSchedulers(), "Only meaningful with Timed ABS and custom scheduler support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/scheduler_deadline.abs"));
    }

    @Test
    public void scheduler_fields() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs() && driver.supportsCustomSchedulers(), "Only meaningful with Timed ABS and custom scheduler support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/scheduler_fields.abs"));
    }

    @Test
    public void scheduler_fields2() throws Exception {
        Assumptions.assumeTrue(driver.supportsExceptions(), "Only meaningful with custom scheduler support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/scheduler_fields2.abs"));
    }

    @Test
    public void resource_accounting() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/resource_accounting.abs"));
    }

    @Test
    public void resource_causes_time_advance() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/resource_causes_time_advance.abs"));
    }

    @Test
    public void resource_causes_time_advance2() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/resource_causes_time_advance2.abs"));
    }

    @Test
    public void resource_and_methods() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/resource_and_methods.abs"));
    }
    @Test
    public void no_time_advance1() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/no_time_advance1.abs"));
    }

    @Test
    public void block_vs_await_time_advance() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/no_time_advance1.abs"));
    }

    @Test
    public void time_advance_multiple_await1() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/time_advance_multiple_await1.abs"));
    }

    @Test
    public void time_advance_multiple_await2() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/time_advance_multiple_await2.abs"));
    }

    @Test
    public void time_advance_multiple_duration() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/time_advance_multiple_duration.abs"));
    }

    @Test
    public void time_advance_future_get() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/time_advance_future_get.abs"));
    }

    @Test
    public void bug274() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/resource_and_time_advance.abs"));
    }

    @Test
    public void resource_and_time_advance2() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/resource_and_time_advance2.abs"));
    }

    @Test
    public void bug276() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue(new File("abssamples/backend/TimeTests/bug276.abs"));
    }

    @Test
    public void dc_in_main() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue("{ [Cost: 10] Bool testresult = timeValue(now()) == 0; }");
    }

    @Test
    public void cost_on_methodcall() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        // Checks for a code generation error in the Java backend
        assertEvalTrue("""
            interface I { Unit doit(); }
            class C implements I {
                Unit doit() { println("done"); }
            }
            {
                I o = new C();
                [Cost: 5] await o!doit();
                Bool testresult = True;
            }
            """);
    }

    @Test
    public void merge_duration_guards() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        // Checks that multiple duration guards are merged instead of
        // being awaited sequentially.
        assertEvalTrue("""
        {
            println(`Time at start: $now()$`);
            await duration(1) & duration(5);
            println(`Time after await: $now()$`);
            Bool testresult = timeValue(now()) == 5;
            println(`testresult: $testresult$`);
        }
        """);
    }

    @Test
    public void reorder_guards() throws Exception {
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        // Checks that we don't block on a future before exhausting
        // duration guards.
        assertEvalTrue("""
        interface I { Unit m(); }

        class C implements I {
            Unit m() { await duration(5); }
        }

        {
            I o = new C();
            Fut<Unit> f = o!m();
            await f? & duration(3);
            Bool testresult = now() == Time(5);
        }
        """);
    }

    @Test
    public void merge_expression_guards() throws Exception {
        Assumptions.assumeFalse(driver.getBackendName() == BackendTestDriver.BackendName.JAVA); // remove this line when bug 484 is fixed
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        // Checks that expression guards are not evaluted one after
        // the other.
        assertEvalTrue("""
        interface I {
            Unit setFlag1(Bool val);
            Unit setFlag2(Bool val);
            Unit m();
            Time getTime();
        }

        class C implements I {
            Time t = now();
            Bool flag1 = False;
            Bool flag2 = False;
            Unit setFlag1(Bool val) { flag1 = val; }
            Unit setFlag2(Bool val) { flag2 = val; }
            Unit m() {
                await flag1 & flag2;
                t = now();
            }
            Time getTime() { return t; }
        }

        {
            I o = new C();
            o!m();
            await o!setFlag1(True);
            await duration(1);
            await o!setFlag1(False);
            await o!setFlag2(True);
            await duration(1);
            await o!setFlag1(True);
            await duration(1);
            Time t = await o!getTime();
            Bool testresult = t == Time(2);
        }
        """);

    }

    @Test
    public void bug484() throws Exception {
        Assumptions.assumeFalse(driver.getBackendName() == BackendTestDriver.BackendName.JAVA); // remove this line when bug 484 is fixed
        Assumptions.assumeTrue(driver.supportsTimedAbs(), "Only meaningful with Timed ABS support");
        assertEvalTrue("""
        interface I {
            Unit setFlag(Bool val);
            Unit m();
            Time getTime();
        }

        class C implements I {
            Time t = now();
            Bool flag = False;
            Unit setFlag(Bool val) { flag = val; }
            Unit m() {
                await flag;
                t = now();
            }
            Time getTime() { return t; }
        }

        {
            I o = new C();
            o!m();
            await o!setFlag(True);
            await duration(1);
            Time t = await o!getTime();
            Bool testresult = t == Time(0);
        }
        """);
    }

}
