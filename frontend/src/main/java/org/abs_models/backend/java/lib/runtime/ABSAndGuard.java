/** 
 * Copyright (c) 2009-2011, The HATS Consortium. All rights reserved. 
 * This file is licensed under the terms of the Modified BSD License.
 */
package org.abs_models.backend.java.lib.runtime;

import java.util.*;
import java.util.stream.Collectors;

/**
 * A guard that composes two guards.  It is enabled whenever both its
 * constituent guards are enabled.
 */
public class ABSAndGuard extends ABSGuard {
    public final List<ABSGuard> guards;

    public ABSAndGuard(COG cog, List<ABSGuard> guards) {
        assert guards.stream().allMatch(g -> g.getCog() == cog) : "Trying to assemble an AndGuard with guards on different cogs";
        super(cog);
        this.guards = List.copyOf(guards); // make it unmodifiable
    }

    @Override
    public boolean staysTrue() {
        return guards.stream().allMatch(ABSGuard::staysTrue);
    }

    @Override
    public boolean isTrue() {
        return guards.stream().allMatch(ABSGuard::isTrue);
    }

    public List<ABSGuard> getGuards() {
        return guards;
    }

    public String toString() {
        return "ANDGuard " + guards.stream().map(ABSGuard::toString).collect(Collectors.joining(" AND "));
    }

    public boolean await() {
        // We don't ourselves notify the cog about idleness; the nested guards
        // will take care of it sequentially.

        // FIXME: this is wrong in general; if both guards are of type
        // DurationGuard, we need to unify their intervals, *not* execute them
        // sequentially.
        boolean result = true;
        for (ABSGuard g : guards) {
            result = result && g.await();
        }
        return result;
    }

    @Override
    public String toABSString() {
        return guards.stream().map(ABSGuard::toABSString).collect(Collectors.joining(" & "));
    }
}
