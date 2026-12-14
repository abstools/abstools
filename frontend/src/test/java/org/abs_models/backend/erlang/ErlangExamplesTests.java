/** 
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.erlang;

import org.abs_models.frontend.typesystem.ExamplesTypeChecking;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIf;
import org.junit.jupiter.params.ParameterizedClass;

@EnabledIf("checkRequired")
@ParameterizedClass(name = "{0}, {1}")
public class ErlangExamplesTests extends ExamplesTypeChecking {

    public ErlangExamplesTests(String input, String product) {
        super(input, product);
    }

    /**
     * Checks whether Erlang is available and new enough to run these
     * tests; the (memoized) result is used by the {@link EnabledIf}
     * class condition.
     */
    public static boolean checkRequired() {
        if (checkRequiredResult == null) {
            checkRequiredResult = ErlangTestDriver.checkErlang();
        }
        return checkRequiredResult;
    }

    private static Boolean checkRequiredResult;

    @Override
    protected void onError(String err) {
        Assumptions.assumeTrue(false, err);
    }

    @Test
    @Override
    public void test() throws Exception {
        super.test();
        new ErlangTestDriver().generateAndCompile(m);
    }

}
