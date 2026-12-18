/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2023 Michael G. Binz
 */
package de.michab.scream;

import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.logging.Level;

import javax.script.ScriptEngine;
import javax.script.ScriptEngineFactory;

import org.smack.application.CliApplication;
import org.smack.util.ServiceManager;
import org.smack.util.resource.ResourceManager;
import org.smack.util.resource.ResourceManager.Resource;

import de.michab.scream.ui.ScreamUi;
import de.michab.scream.util.LogUtil;

/**
 * Facade to the Scheme interpreter.
 *
 * @author Michael G. Binz
 */
public class Scream extends CliApplication implements ScriptEngineFactory
{
    /**
     * Reads the resources.  Terminates the application if any problem occurs.
     * This represents the very first phase of boot up.
     */
    static
    {
        org.smack.util.ServiceManager.getApplicationService(
                org.smack.util.resource.ResourceManager.class )
        .injectResources( Scream.class );

        LogUtil.setLevel(
                Level.WARNING,
                Scream.class.getPackage().getName() );
    }

    @Resource
    private static String engineName;
    @Resource
    private static String engineVersion;
    @Resource
    private static String[] extensions;
    @Resource
    private static String[] names;
    @Resource
    private static String languageName;
    @Resource
    private static String languageVersion;

    /**
     * Creates an instance of an working Scheme interpreter.
     *
     * @param in The reader to use.
     * @param out The writer to use by this interpreter.
     */
    public Scream()
    {
        ServiceManager.getApplicationService( ResourceManager.class )
            .injectResources( Scream.class );
    }

    @Command
    public void ui()
        throws Exception
    {
        ScreamUi.main(new String[0]);
    }

    @Command
    protected void console() throws Exception {
        Thread.currentThread().setName( "screamMain" );

        var engine = new Scream().getScriptEngine();

        // The possible scriptException is handled by the CliApplication.
        engine.eval(
            String.format("(scream:repl (current-input-port) (current-output-port) \"%s v%s\")",
            getEngineName(),
            getEngineVersion()) );
    }

    /**
     * Entry point. Reads Scheme source from stdin, evaluates it and prints
     * the result of the evaluation to stdout.  On an evaluation error the
     * message is printed to stderr and the process exits with status 1.
     */
    public static void main( String[] argv ) throws Exception
    {
        launch( Scream::new, argv );
    }

    @Override
    public String getEngineName() {
        return engineName;
    }

    @Override
    public String getEngineVersion() {
        return engineVersion;
    }

    @Override
    public List<String> getExtensions() {
        return Arrays.asList( extensions );
    }

    @Override
    public List<String> getMimeTypes() {
        return Collections.emptyList();
    }

    @Override
    public List<String> getNames() {
        return Arrays.asList( names );
    }

    @Override
    public String getLanguageName() {
        return languageName;
    }

    @Override
    public String getLanguageVersion() {
        return languageVersion;
    }

    @Override
    public Object getParameter(String key) {
        // TODO Auto-generated method stub
        return null;
    }

    @Override
    public String getMethodCallSyntax(String obj, String m, String... args) {
        // TODO Auto-generated method stub
        return null;
    }

    @Override
    public String getOutputStatement(String toDisplay) {
        // TODO Auto-generated method stub
        return null;
    }

    @Override
    public String getProgram(String... statements) {
        // TODO Auto-generated method stub
        return null;
    }

    @Override
    public ScriptEngine getScriptEngine()
    {
        try {
            return new ScreamEvaluator(
                    this );
        }
        catch ( RuntimeX rx )
        {
            throw new InternalError( rx );
        }
    }
}
