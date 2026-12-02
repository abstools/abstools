package org.abs_models.backend.maude;

import org.abs_models.backend.common.AwaitGuardTests;
import org.abs_models.backend.common.SemanticTests;
import org.junit.Assume;
import org.junit.Before;
import org.junit.runner.RunWith;
import org.junit.runners.BlockJUnit4ClassRunner;

@RunWith(BlockJUnit4ClassRunner.class)
public class MaudeAwaitGuardTest extends AwaitGuardTests {
    public MaudeAwaitGuardTest() {
        super(new MaudeTestDriver(MaudeCompiler.SIMULATOR.EQ_TIMED));
    }
    @Before public void requireMaude() {
        Assume.assumeTrue(SemanticTests.checkMaude());
    }
}
