/**
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.frontend.deadlock;

import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedClass;

import deadlock.analyser.Analyser;
import org.abs_models.frontend.typesystem.CaseStudyTypeChecking;

@ParameterizedClass(name = "{0}")
public class DeadlockCasestudies extends CaseStudyTypeChecking {

    public DeadlockCasestudies(String input) {
        super(input);
    }

    @Test @Override
    public void test() throws Exception {
        super.test();
        Assumptions.assumeTrue(m.hasMainBlock(), "Needs main block");
       (new Analyser()).deadlockAnalysis(m, true, 2, 2, System.out);
    }
}
