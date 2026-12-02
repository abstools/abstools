package org.abs_models.backend.maude;

import org.abs_models.backend.common.SemanticTests;
import org.junit.Assume;
import org.junit.Before;
import org.junit.Test;

public class MaudeBuiltinMaxTest extends MaudeTests {
    public MaudeBuiltinMaxTest() { super(MaudeCompiler.SIMULATOR.EQ_TIMED); }
    @Before public void requireMaude() { Assume.assumeTrue(SemanticTests.checkMaude()); }
    @Test public void integerMaximum() throws Exception {
        assertTrueMaude("module BackendTest; { Bool testresult = max(2, 5) == 5 && max(5, 2) == 5 && max(3, 3) == 3; }");
    }
    @Test public void rationalMaximum() throws Exception {
        assertTrueMaude("module BackendTest; { Bool testresult = max(1/2, 3/4) == 3/4 && max(3/4, 1/2) == 3/4; }");
    }
    @Test public void stringMaximum() throws Exception {
        assertTrueMaude("module BackendTest; { Bool testresult = max(\"a\", \"b\") == \"b\"; }");
    }
    @Test public void booleanMaximum() throws Exception {
        assertTrueMaude("module BackendTest; { Bool testresult = max(False, True) == True; }");
    }
}
