package de.michab.scream.ui;

import java.awt.event.ActionEvent;
import java.awt.event.InputEvent;
import java.awt.event.KeyEvent;

import javax.swing.AbstractAction;
import javax.swing.Action;
import javax.swing.JTextArea;
import javax.swing.KeyStroke;
import javax.swing.undo.UndoManager;

/** Undo history for one composition area, shared by its menu and shortcuts. */
final class CompositionHistory
{
    private final UndoManager history = new UndoManager();

    private final Action undo = new AbstractAction()
    {
        @Override
        public void actionPerformed( ActionEvent event )
        {
            if ( history.canUndo() )
                history.undo();
            refresh();
        }
    };

    private final Action redo = new AbstractAction()
    {
        @Override
        public void actionPerformed( ActionEvent event )
        {
            if ( history.canRedo() )
                history.redo();
            refresh();
        }
    };

    private void refresh()
    {
        undo.putValue( Action.NAME, history.getUndoPresentationName() );
        redo.putValue( Action.NAME, history.getRedoPresentationName() );
        undo.setEnabled( history.canUndo() );
        redo.setEnabled( history.canRedo() );
    }

    static void install( JTextArea area, int shortcutMask )
    {
        new CompositionHistory( area, shortcutMask );
    }

    private CompositionHistory( JTextArea area, int shortcutMask )
    {
        area.getDocument().addUndoableEditListener( event -> {
            history.addEdit( event.getEdit() );
            refresh();
        } );
        refresh();

        var undoKey = KeyStroke.getKeyStroke( KeyEvent.VK_Z, shortcutMask );
        var redoKey = KeyStroke.getKeyStroke( KeyEvent.VK_Z, shortcutMask | InputEvent.SHIFT_DOWN_MASK );
        undo.putValue( Action.ACCELERATOR_KEY, undoKey );
        redo.putValue( Action.ACCELERATOR_KEY, redoKey );

        var menu = area.getComponentPopupMenu();
        menu.addSeparator();
        menu.add( undo );
        menu.add( redo );

        area.getInputMap().put( undoKey, "undo" );
        area.getInputMap().put( redoKey, "redo" );
        area.getInputMap().put( KeyStroke.getKeyStroke( KeyEvent.VK_Y, shortcutMask ), "redo" );
        area.getActionMap().put( "undo", undo );
        area.getActionMap().put( "redo", redo );
    }
}
