package org.abs_models.frontend.pardef;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;

import org.abs_models.frontend.ast.Decl;
import org.abs_models.frontend.ast.FunctionDecl;
import org.abs_models.frontend.ast.Model;
import org.abs_models.frontend.ast.PartialFunctionDecl;
import org.abs_models.frontend.typechecker.KindedName;

import java.util.regex.Pattern;

/**
 * A base class for test classes testing the correct expansion of partial function definitions.
 */
public abstract class AbstractPartialFunctionTest extends PardefTest {

    protected FunctionDecl assertHasFunction(Model model, String regex) {
        FunctionDecl result = getFunction(model, Pattern.compile(regex));
        String errorMessage = "No expanded function with name " + regex + " created"
            + " (functions: " + getFunctions(model) + ")";
        assertNotNull(result, errorMessage);
        Decl decl = model.lookup(new KindedName(KindedName.Kind.FUN, result.getName()));
        assertFalse(decl.isUnknown(), "Could not lookup function " + result.getName());
        return result;
    }

    protected Model testExpand(Model model, String... expectedNames) {
        model = expand(model);
        for (String expectedName : expectedNames) {
            assertHasFunction(model, expandedName(expectedName));
        }
        return model;
    }

    protected PartialFunctionDecl getPartialFunction(Model model, String regex) {
        Pattern pattern = Pattern.compile(regex);
        for (PartialFunctionDecl func : model.findChildren(PartialFunctionDecl.class)) {
            if (pattern.matcher(func.getName()).matches()) {
                return func;
            }
        }
        return null;
    }
}
