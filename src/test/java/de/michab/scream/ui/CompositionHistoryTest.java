package de.michab.scream.ui;

import static java.awt.event.InputEvent.CTRL_DOWN_MASK;
import static java.awt.event.InputEvent.SHIFT_DOWN_MASK;
import static java.awt.event.KeyEvent.VK_Y;
import static java.awt.event.KeyEvent.VK_Z;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import javax.swing.Action;
import javax.swing.JMenuItem;
import javax.swing.JPopupMenu;
import javax.swing.JTextArea;
import javax.swing.KeyStroke;
import javax.swing.SwingUtilities;

import org.junit.jupiter.api.Test;

class CompositionHistoryTest
{
    private static Action action( JTextArea area, int key, int modifiers )
    {
        var name = area.getInputMap().get( KeyStroke.getKeyStroke( key, modifiers ) );
        return area.getActionMap().get( name );
    }

    @Test
    void restoresEditsWithoutUndoingTheSavedText() throws Exception
    {
        SwingUtilities.invokeAndWait( () -> {
            var area = new JTextArea( "saved" );
            var menu = new JPopupMenu();
            area.setComponentPopupMenu( menu );
            CompositionHistory.install( area, CTRL_DOWN_MASK );

            var undo = action( area, VK_Z, CTRL_DOWN_MASK );
            var redo = action( area, VK_Z, CTRL_DOWN_MASK | SHIFT_DOWN_MASK );
            assertSame( redo, action( area, VK_Y, CTRL_DOWN_MASK ) );
            assertFalse( undo.isEnabled() );
            assertFalse( redo.isEnabled() );

            area.append( " text" );
            assertTrue( undo.isEnabled() );
            var item = (JMenuItem)menu.getComponent( menu.getComponentCount() - 2 );
            assertSame( undo, item.getAction() );
            item.doClick( 0 );
            assertEquals( "saved", area.getText() );
            assertFalse( undo.isEnabled() );
            assertTrue( redo.isEnabled() );

            redo.actionPerformed( null );
            assertEquals( "saved text", area.getText() );
            undo.actionPerformed( null );
            area.append( " replacement" );
            assertFalse( redo.isEnabled() );
            assertEquals( "saved replacement", area.getText() );
        } );
    }
}
