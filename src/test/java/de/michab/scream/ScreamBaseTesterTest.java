/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2024 Michael G. Binz
 */
package de.michab.scream;

import org.junit.jupiter.api.Test;

/**
 * Tests the test support provided by {@link ScreamBaseTest}.
 */
public class ScreamBaseTesterTest extends ScreamBaseTest
{
    @Test
    public void makeTester_test() throws Exception
    {
        var t = makeTester();

        // Uses state. 'a is defined in step 1.
        t.execute( "(define a 1)" );
        // 'a referenced in step 2.
        t.expectFco( "a", "1" );
    }
}
