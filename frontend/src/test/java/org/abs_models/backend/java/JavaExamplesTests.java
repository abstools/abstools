/** 
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.java;

import org.abs_models.frontend.typesystem.ExamplesTypeChecking;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedClass;

import static org.abs_models.backend.java.JavaBackendTest.*;

@ParameterizedClass(name = "{0}, {1}")
public class JavaExamplesTests extends ExamplesTypeChecking {

    public JavaExamplesTests(String input, String product) {
        super(input,product);
    }

    @Override
    protected void onError(String err) {
        Assumptions.assumeTrue(false, err);
    }

    @Test @Override
    public void test() throws Exception {
        // 10wikipediadocstokenized.abs leads to a stack overflow
        // involving
        // org.eclipse.jdt.internal.compiler.ast.AllocationExpression.resolveType,
        // not much we can test here
        Assumptions.assumeFalse(input.equals("abssamples/10wikipediadocstokenized.abs"));
        super.test();
        assertValidJava(getJavaCode(m));
    }

}
