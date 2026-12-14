/** 
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.frontend.typesystem;

import org.abs_models.frontend.analyser.SemanticConditionList;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.params.ParameterizedClass;

import org.abs_models.frontend.ast.Model;
import org.abs_models.frontend.parser.ParseSamplesTest;

@ParameterizedClass(name = "{0}, {1}")
public class ExamplesTypeChecking extends ParseSamplesTest {

    public ExamplesTypeChecking(String input, String product) {
        super(input,product);
    }

    /**
     * May be refined to Assumptions.assumeTrue(false, err) when
     * reusing this code for other test runners.
     */
    protected void onError(String err) {
        Assertions.fail(err);
    }

    protected Model parse(String input) throws Exception {
        Model m = assertTypeCheckFileOk(input);
        if (product != null) {
            m.collapseTraitModifiers();
            m.flattenForProduct(product);
            final SemanticConditionList errors = m.getErrors();
            if (errors.containsErrors())
                onError(errors.getFirstError().getMessage());
            m.typeCheck(errors);
            if (errors.containsErrors())
                onError(errors.getFirstError().getMessage());
        }
        return m;
    }
}
