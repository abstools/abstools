/**
 * Copyright (c) 2021, Rudolf Schlatte.
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.common;

import java.io.File;

import org.abs_models.ABSTest;
import org.abs_models.backend.BackendTestDriver;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedClass;
import org.junit.jupiter.params.provider.MethodSource;

@ParameterizedClass(name = "{0}")
@MethodSource("org.abs_models.backend.common.SemanticTests#drivers")
public class DataSourceTests extends SemanticTests {

    public DataSourceTests(BackendTestDriver d) {
        super(d);
    }

    @Test
    public void testQueryContainingStringLiteral() throws Exception {
        ABSTest.assertParse(
            """
            def List<String> fstring_with_literal() = builtin(sqlite3,
            "test.sqlite3",
            `SELECT string_value FROM test_table WHERE string_value = "hello"`);
            """);
    }

    @Test
    public void readFromSQLite3() throws Exception {
        Assumptions.assumeTrue(driver.supportsSQLite(), "Only meaningful with SQLite support");
        assertEvalTrueWithTestfiles(new File("abssamples/backend/DatasourceTests/sqlite3.abs"),
                                    new File("sqlite3/test.sqlite3"));
     }

    @Test
    public void readFromSQLite3WithParameters() throws Exception {
        Assumptions.assumeTrue(driver.supportsSQLite(), "Only meaningful with SQLite support");
        assertEvalTrueWithTestfiles(new File("abssamples/backend/DatasourceTests/sqlite3_parameters.abs"),
            new File("sqlite3/test.sqlite3"));
    }

    @Test
    public void readFromSQLite3WithFunctions() throws Exception {
        Assumptions.assumeTrue(driver.supportsSQLite(), "Only meaningful with SQLite support");
        assertEvalTrueWithTestfiles(new File("abssamples/backend/DatasourceTests/sqlite3_functioncall_parameters.abs"),
            new File("sqlite3/test.sqlite3"));
    }

    @Test
    public void selectSparql() throws Exception {
        Assumptions.assumeTrue(driver.supportsSPARQL(), "Only meaningful with SPARQL support");
        assertEvalTrue(new File("abssamples/backend/DatasourceTests/sparql_select.abs"));
    }

    @Test
    public void selectSparqlWithParameters() throws Exception {
        Assumptions.assumeTrue(driver.supportsSPARQL(), "Only meaningful with SPARQL support");
        assertEvalTrue(new File("abssamples/backend/DatasourceTests/sparql_select_parameters.abs"));
    }

    @Test
    public void selectSparqlWithDomainAnnotation() throws Exception {
        Assumptions.assumeTrue(driver.supportsSPARQL(), "Only meaningful with SPARQL support");
        assertEvalTrue(new File("abssamples/backend/DatasourceTests/sparql_select_domainclasses.abs"));
    }

    @Test
    public void askSparql() throws Exception {
        Assumptions.assumeTrue(driver.supportsSPARQL(), "Only meaningful with SPARQL support");
        assertEvalTrue(new File("abssamples/backend/DatasourceTests/sparql_ask.abs"));
    }

}
