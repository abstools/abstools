package org.abs_models.frontend.parser;

import org.abs_models.frontend.FrontendTest;
import org.abs_models.frontend.ast.*;
import org.junit.Test;
import static org.abs_models.ABSTest.Config.TYPE_CHECK;
import static org.junit.Assert.*;

public class AwaitGuardNormalizationTest extends FrontendTest {
    private Guard guard(String source) {
        Model model = assertParse(source, TYPE_CHECK);
        return model.lookupModule("UnitTest").findChildren(AwaitStmt.class).iterator().next().getGuard();
    }

    @Test public void mergeDurationBoundsAtRuntime() {
        DurationGuard g = (DurationGuard) guard(
            "{ Rat a = 1/2; Rat b = 3/2; await duration(a, b) & duration(2, 4); }");
        FnApp lower = (FnApp) g.getMin();
        FnApp upper = (FnApp) g.getMax();
        assertEquals("ABS.StdLib.max", lower.getName());
        assertEquals("ABS.StdLib.max", upper.getName());
        assertEquals("a", ((VarUse) lower.getParam(0)).getName());
        assertEquals("2", ((IntLiteral) lower.getParam(1)).getContent());
        assertEquals("b", ((VarUse) upper.getParam(0)).getName());
        assertEquals("4", ((IntLiteral) upper.getParam(1)).getContent());
    }

    @Test public void orderDurationFuturesAndOneBooleanGuard() {
        AndGuard g = (AndGuard) guard(
            "{ Fut<Unit> f; Fut<Unit> h; Bool b = True; "
            + "await b & f? & duration(1, 15) & True & h? & duration(8, 9); }");
        assertEquals(4, g.getNumGuard());
        assertTrue(g.getGuard(0) instanceof DurationGuard);
        assertEquals("f", ((VarUse) ((ClaimGuard) g.getGuard(1)).getVar()).getName());
        assertEquals("h", ((VarUse) ((ClaimGuard) g.getGuard(2)).getVar()).getName());
        assertTrue(((ExpGuard) g.getGuard(3)).getPureExp() instanceof AndBoolExp);
    }

    @Test public void mergeOnlyBooleanGuards() {
        ExpGuard g = (ExpGuard) guard("{ Bool b = True; await b & True & b; }");
        assertTrue(g.getPureExp() instanceof AndBoolExp);
        assertTrue(((AndBoolExp) g.getPureExp()).getLeft() instanceof AndBoolExp);
    }

    @Test public void futureOnlyConjunctionKeepsOrder() {
        AndGuard g = (AndGuard) guard("{ Fut<Unit> f; Fut<Unit> h; await f? & h?; }");
        assertEquals(2, g.getNumGuard());
        assertEquals("f", ((VarUse) ((ClaimGuard) g.getGuard(0)).getVar()).getName());
        assertEquals("h", ((VarUse) ((ClaimGuard) g.getGuard(1)).getVar()).getName());
    }

    @Test public void fieldFutureRemainsAFieldReference() {
        AndGuard g = (AndGuard) guard("class C { Fut<Unit> f; Bool b = True; "
            + "Unit m() { await b & this.f? & duration(2, 3); } }");
        assertTrue(((ClaimGuard) g.getGuard(1)).getVar() instanceof FieldUse);
        assertTrue(g.getGuard(2) instanceof ExpGuard);
    }

    @Test public void normalizeClassMethodAndDeltaMethod() {
        Model model = assertParse("class C { Unit m() { await duration(1, 2) & duration(3, 4); } } "
            + "delta D; modifies class C { modifies Unit m() { "
            + "await duration(5, 6) & duration(7, 8); } }");
        int count = 0;
        for (AwaitStmt await : model.getCompilationUnit(model.getNumCompilationUnit() - 1).findChildren(AwaitStmt.class)) {
            assertTrue(await.getGuard() instanceof DurationGuard);
            count++;
        }
        assertEquals(2, count);
    }

    @Test public void singleGuardIsUnchanged() {
        DurationGuard g = (DurationGuard) guard("{ await duration(1, 2); }");
        assertTrue(g.getMin() instanceof IntLiteral);
        assertTrue(g.getMax() instanceof IntLiteral);
    }

    @Test public void everyOrderingHasTheSameNormalForm() {
        String[] leaves = {"duration(1, 15)", "duration(8, 9)", "f?", "True"};
        StringBuilder source = new StringBuilder("{ Fut<Unit> f; ");
        for (int a = 0; a < 4; a++) for (int b = 0; b < 4; b++)
            for (int c = 0; c < 4; c++) for (int d = 0; d < 4; d++) {
                if (a == b || a == c || a == d || b == c || b == d || c == d) continue;
                source.append("await ").append(leaves[a]).append(" & ")
                    .append(leaves[b]).append(" & ").append(leaves[c])
                    .append(" & ").append(leaves[d]).append("; ");
            }
        Model model = assertParse(source.append("}").toString(), TYPE_CHECK);
        int count = 0;
        for (AwaitStmt await : model.getCompilationUnit(model.getNumCompilationUnit() - 1).findChildren(AwaitStmt.class)) {
            AndGuard g = (AndGuard) await.getGuard();
            assertEquals(3, g.getNumGuard());
            assertTrue(g.getGuard(0) instanceof DurationGuard);
            assertTrue(g.getGuard(1) instanceof ClaimGuard);
            assertTrue(g.getGuard(2) instanceof ExpGuard);
            count++;
        }
        assertEquals(24, count);
    }

    @Test public void generatedMaximumIsFullyQualified() {
        DurationGuard g = (DurationGuard) guard(
            "{ await duration(1) & duration(2); }");
        assertEquals("ABS.StdLib.max", ((FnApp) g.getMin()).getName());
        assertEquals("ABS.StdLib.max", ((FnApp) g.getMax()).getName());
    }

    @Test public void normalizationIsIdempotent() {
        Model model = assertParse("{ await duration(1, 2) & duration(3, 4) & True & True; }");
        String before = model.toString();
        ASTPreProcessor preprocessor = new ASTPreProcessor();
        preprocessor.preprocess(model.getCompilationUnit(model.getNumCompilationUnit() - 1));
        assertEquals(before, model.toString());
    }
}
