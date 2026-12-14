/** 
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.common;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedClass;
import org.junit.jupiter.params.provider.MethodSource;

import org.abs_models.backend.BackendTestDriver;

@ParameterizedClass(name = "{0}")
@MethodSource("org.abs_models.backend.common.SemanticTests#drivers")
public class DeltaTests extends SemanticTests {
    public DeltaTests(BackendTestDriver d) {
        super(d);
    }

    static String INTERFACE_I = "interface I { Int m(); } ";
    static String CLASS_C = "class C implements I { Int m() { return 1; } } ";
    static String DELTA_D = "delta D; modifies class BackendTest.C {modifies Int m() { return 2; }} ";
    static String CALL_ORIGINAL = "{Bool testresult = False; Int s = 0; I i; i = new local C(); s = i.m(); testresult = s == 1;}";
    static String CALL_DELTA = "{Bool testresult = False; Int s = 0; I i; i = new local C(); s = i.m(); testresult = s == 2;}";

    @Test
    public void nonAppliedDelta() throws Exception {
        assertEvalTrue(INTERFACE_I + CLASS_C + CALL_ORIGINAL + DELTA_D);
    }
    // TODO: design a way to give arguments to assertEvalTrue (we will need this
    // when selecting among products as well, later).
}
