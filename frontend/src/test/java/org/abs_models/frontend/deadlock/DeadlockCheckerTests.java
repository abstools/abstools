/**
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.frontend.deadlock;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.params.ParameterizedClass;

import deadlock.analyser.Analyser;
import org.abs_models.frontend.ast.Model;
import org.abs_models.frontend.typesystem.ExamplesTypeChecking;

@ParameterizedClass(name = "{0}, {1}")
public class DeadlockCheckerTests extends ExamplesTypeChecking {

    public DeadlockCheckerTests(String input, String product) {
        super(input, product);
    }

    @Override
    protected void onError(String err) {
        Assumptions.assumeTrue(false, err);
    }

    @Override
    protected Model parse(String input) throws Exception {
        Model m = super.parse(input);
        Assertions.assertNotNull(m);
        Assumptions.assumeTrue(m.hasMainBlock());
        (new Analyser()).deadlockAnalysis(m, true, 2, 2, System.out);
        return m;
    }
}
