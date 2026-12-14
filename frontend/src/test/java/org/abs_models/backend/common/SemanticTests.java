/**
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.common;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;

import java.io.File;
import java.io.IOException;
import java.util.LinkedList;
import java.util.List;

import org.abs_models.ABSTest;
import org.abs_models.backend.BackendTestDriver;
import org.abs_models.backend.erlang.ErlangTestDriver;
import org.abs_models.backend.java.JavaTestDriver;
import org.abs_models.frontend.ast.Model;

public abstract class SemanticTests {
    final protected BackendTestDriver driver;

    public SemanticTests(BackendTestDriver d) {
        driver = d;
    }

    public static boolean checkMaude() {
        return checkProg("maude");
    }

    public static boolean checkProg(String... prog) {
        ProcessBuilder pb = new ProcessBuilder();
        pb.command(prog);
        try {
            Process p = pb.start();
            p.destroy();
            return true;
        } catch (IOException e) {
            return false;
        }
    }

    /**
     * The backends the semantic tests are run against.  The concrete test
     * classes in this package use this via {@code @ParameterizedClass} and
     * {@code @MethodSource}; each test class is instantiated once per
     * driver through the {@link #SemanticTests(BackendTestDriver)}
     * constructor.
     */
    public static List<BackendTestDriver> drivers() {
        final List<BackendTestDriver> drivers = new LinkedList<>();
        /* TODO: Mark Maude tests as ignored instead of just missing them */
        /*
         * TODO: For the Java backend, we just use different RUNTIME options,
         * not code-gen options. So we could actually just compile the code to
         * Java once, and then run it with the different options.
         */
        drivers.add(new JavaTestDriver());
        drivers.add(new JavaTestDriver(1));
        if (ErlangTestDriver.checkErlang()) {
            drivers.add(new ErlangTestDriver());
        }
        // FIXME: enable after #302 is done, {new
        // JavaTestDriver(){{absArgs.add("-taskScheduler=simple");}} }
        return drivers;
    }

    public void assertEvalTrue(String absCode) throws Exception {
        driver.assertEvalTrue("module BackendTest; " + absCode);
    }

    public void assertEvalTrue(Model m) throws Exception {
        assertNotNull(m.lookupModule("BackendTest"));
        driver.assertEvalTrue(m);
    }

    /**
     * Runs the given test case, with the named files accessible from the model.
     *
     * The test runner will look for the files below the path
     * `frontend/src/test/resources/`.  Within the ABS test case, the files
     * named by f should be used without a directory prefix, since they will
     * all be copied to the same backend-specific location.
     *
     * @param model The file containing the ABS test case.
     * @param f The files to be made accessible.
     */
    public void assertEvalTrueWithTestfiles(File model, File... f) throws Exception {
        Model m = ABSTest.assertParseFileOk(model.getPath());
        assertFalse(m.hasParserErrors());
        assertFalse(m.hasTypeErrors());
        assertNotNull(m.lookupModule("BackendTest"));
        driver.assertEvalTrueWithTestfiles(m, f);
    }

    public void assertEvalTrue(File f) throws Exception {
        Model m = ABSTest.assertParseFileOk(f.getPath());
        assertFalse(m.hasParserErrors());
        assertFalse(m.hasTypeErrors());
        assertEvalTrue(m);
    }

    public void assertEvalFails(String absCode) throws Exception {
        driver.assertEvalFails("module BackendTest; " + absCode);
    }
}
