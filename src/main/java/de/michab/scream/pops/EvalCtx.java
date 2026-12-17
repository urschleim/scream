/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2022-2026 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;

/**
 * An evaluation context holding a value and an environment.  It is passed
 * along the chain of continuations during evaluation.
 * 
 * When passed into an evaluation the environment represents the environment
 * to be used in the evaluation.  The passed-in value is not used.
 * When passed out of an evaluation, the fco represents the result of the evaluation and
 * the environment is the environment to be used in the next step of evaluation.
 */
public final class EvalCtx
{
    private FirstClassObject fco;
    private Environment env;

    @Deprecated
    public EvalCtx( FirstClassObject value, Environment env )
    {
        this.fco = value;
        this.env = env;
    }
    public EvalCtx( Environment env )
    {
        this.fco = Cons.NIL;
        this.env = env;
    }

    public FirstClassObject getValue()
    {
        return fco;
    }
    public EvalCtx setValue( FirstClassObject fco )
    {
        this.fco = fco;
        return this;
    }

    public Environment getEnvironment()
    {
        return env;
    }
    public EvalCtx setEnvironment( Environment env )
    {
        this.env = env;
        return this;
    }
}
    