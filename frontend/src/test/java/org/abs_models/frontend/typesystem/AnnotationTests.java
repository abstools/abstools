/** 
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.frontend.typesystem;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.List;

import org.abs_models.frontend.FrontendTest;
import org.abs_models.frontend.ast.ClassDecl;
import org.abs_models.frontend.ast.DataConstructorExp;
import org.abs_models.frontend.ast.Model;
import org.abs_models.frontend.ast.VarDeclStmt;
import org.abs_models.frontend.typechecker.Type;
import org.abs_models.frontend.typechecker.TypeAnnotation;
import org.junit.jupiter.api.Test;

public class AnnotationTests extends FrontendTest {

    static final String TEST_ANN = "interface I { [Far] I farM(); [Near] I localM(); } ";
    
    @Test
    public void testVarDecl() {
        Model m = assertParseOkAnn("{ [Near] I i; }");
        VarDeclStmt v = ((VarDeclStmt)m.getMainBlock().getStmt(0));
        assertHasLocAnnotation(v.getVarDecl().getType(),"Near");
    }
    
    @Test
    public void testMethodParam() {
        Model m = assertParseOkAnn("class C { Unit m([Far] I i) { } }");
        ClassDecl decl = getFirstClassDecl(m);
        assertHasLocAnnotation(decl.getMethod(0).getMethodSig().getParam(0).getType(),"Far");
    }

    @Test
    public void testFieldDecl() {
        Model m = assertParseOkAnn("class C { [Far] I i; }");
        ClassDecl decl = getFirstClassDecl(m);
        assertHasLocAnnotation(decl.getField(0).getType(),"Far");
    }

    @Test
    public void testClassParam() {
        Model m = assertParseOkAnn("class C([Far] I i) { }");
        ClassDecl decl = getFirstClassDecl(m);
        assertHasLocAnnotation(decl.getParam(0).getType(),"Far");
    }
    
    private Model assertParseOkAnn(String exampleCode) {
        return assertParse(TEST_ANN+exampleCode);
    }

    private void assertHasLocAnnotation(Type t, String s) {
        List<TypeAnnotation> anns = t.getTypeAnnotations();
        TypeAnnotation a = anns.get(0);
        assertEquals("LocationType",a.getType().getSimpleName());
        assertEquals(s, ((DataConstructorExp)a.getValue()).getDecl().getName());
    }

    private void testHTTPNameAnnotation() {
        assertTypeOK("interface P {} class P implements P {} { [HTTPName: \"P\"] new P(); }");
    }
}
