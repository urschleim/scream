/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2026 Michael G. Binz
 */
package de.michab.scream.fcos;

import java.util.Objects;

import de.michab.scream.RuntimeX;

/**
 * Makes a {@link RuntimeX} available as a first-class object.  This is
 * what an exception handler installed by {@code with-exception-handler}
 * receives if the error was not raised by {@code (raise obj)} but by the
 * system or by {@code (error ...)}.
 *
 * @author Michael Binz
 */
public class ErrorObject
    extends FirstClassObject
{
    /**
     * The name of the type as used by error reporting.
     *
     * @see FirstClassObject#typename()
     */
    public static final String TYPE_NAME = "error-object";

    private final RuntimeX _runtimeX;

    /**
     * Creates an instance.
     *
     * @param runtimeX The wrapped exception.
     */
    public ErrorObject( RuntimeX runtimeX )
    {
        _runtimeX = Objects.requireNonNull( runtimeX );

        setConstant();
    }

    /**
     * @return The wrapped exception.
     */
    public RuntimeX getRuntimeX()
    {
        return _runtimeX;
    }

    @Override
    public String toString()
    {
        return _runtimeX.getMessage();
    }

    @Override
    public Object toJava()
    {
        return _runtimeX;
    }
}
