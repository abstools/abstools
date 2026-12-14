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
public class ModuleSystemTests extends SemanticTests {
    public ModuleSystemTests(BackendTestDriver d) {
        super(d);
    }

    @Test
    public void simpleModule() throws Exception {
        assertEvalTrue("module A; export Foo, Bar; data Foo = Bar; module Test; import A.Foo, A.Bar;"
                + " { A.Foo f = A.Bar; Bool testresult = True; } ");
    }

    @Test
    public void duplicateNameInDifferntModules() throws Exception {
        assertEvalTrue("module A; data Foo = Baz; module B; data Foo = Bar; { Foo f = Bar; Bool testresult = True; }");
    }

}
