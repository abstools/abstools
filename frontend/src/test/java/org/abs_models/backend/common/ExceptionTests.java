/**
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.common;

import java.io.File;

import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedClass;
import org.junit.jupiter.params.provider.MethodSource;

import org.abs_models.backend.BackendTestDriver;
import org.abs_models.backend.BackendTestDriver.BackendName;

@ParameterizedClass(name = "{0}")
@MethodSource("org.abs_models.backend.common.SemanticTests#drivers")
public class ExceptionTests extends SemanticTests {
   public ExceptionTests(BackendTestDriver d) {
      super(d);
   }
        
   @Test
   public void ticket175() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA, "Not implemented on Java backend yet");
       assertEvalTrue(new File("abssamples/backend/StmtTests/exception_ticket175.abs"));
   }
 
   @Test
   public void testException() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA, "Not implemented on Java backend yet");
       assertEvalTrue("exception MyE(Bool); { Bool testresult = False; try throw MyE(True); catch MyE(value) => testresult = value; }");
   }
   
   @Test
   public void divByZero() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.MAUDE, "Not implemented on Maude backend yet");
       assertEvalFails("{Bool testresult = 1/0 != 0;}");
   }

   @Test
   public void divByZeroCaught() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA || driver.getBackendName() == BackendName.MAUDE, "Not implemented on Java / Maude backend yet");
       assertEvalTrue("{Bool testresult = False; try 1/0; catch DivisionByZeroException => testresult = True; }");
   }

   @Test
   public void testExceptionPropagation() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA, "Not implemented on Java backend yet");
       assertEvalTrue(new File("abssamples/backend/StmtTests/exception_propagation.abs"));
   }
   
   @Test
   public void testExceptionNoPropagation() throws Exception {
       // https://github.com/abstools/abstools/issues/115
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA, "Not implemented on Java backend yet");
       assertEvalTrue(new File("abssamples/backend/StmtTests/exception_no_propagation.abs"));
   }
   
   @Test
   public void testExceptionNullFuture() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA || driver.getBackendName() == BackendName.MAUDE, "Not implemented on Java / Maude backend yet");
       assertEvalTrue(new File("abssamples/backend/StmtTests/exception_nullfuture.abs"));
   }

   @Test
   public void testExceptionGuard() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA || driver.getBackendName() == BackendName.MAUDE, "Not implemented on Java / Maude backend yet");
       assertEvalTrue(new File("abssamples/backend/ObjectTests/exception_guard.abs"));
   }

   @Test
   public void testExceptionGuardCaught() throws Exception {
       Assumptions.assumeFalse(driver.getBackendName() == BackendName.JAVA || driver.getBackendName() == BackendName.MAUDE, "Not implemented on Java / Maude backend yet");
       assertEvalTrue(new File("abssamples/backend/ObjectTests/exception_guard_caught.abs"));
   }
}
