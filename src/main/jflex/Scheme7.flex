/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2024 Michael G. Binz
 */

//
// A scanner definition for Scheme r7rs 7.1.1 p61 
//

package de.michab.scream.frontend;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.fcos.Number;
import de.michab.scream.fcos.SchemeString;
import de.michab.scream.fcos.Symbol;
import de.michab.scream.frontend.Token.Tk;
import de.michab.scream.util.SourcePosition;
import de.michab.scream.frontend.SchemeParser;
import org.smack.util.StringUtil;

%%

/* Defines the name and the visibility modifiers for the generated class. */
%class SchemeScanner7
%public
%final
%ctorarg String filename
%ctorarg SchemeParser parser
%init{
  _filename = filename;
  _parser = parser;
%init}

// Create a main function in the scanner class for testing purposes.
// %debug

/* Defines the name, return type and thrown exceptions for the scanning
 * method. */
%function getNextToken
%type Token
%yylexthrow RuntimeX

/* Scanner should be able to scan unicode. */
%unicode
/* Enable line and column counting. */
%line
%column

%{
private int commentNestCount = 0;

private static Symbol SCANNER_NAME = Symbol.createObject( "scanner" );

private int getLine()
{
  return yyline+1;
}
private int getColumn()
{
  return yycolumn+1;
}

private final String _filename;

private final SchemeParser _parser;

/**
 * Checks if the scanner buffer holds input that was read from the
 * underlying reader but not yet scanned, ignoring whitespace.  Never
 * reads from the underlying reader and therefore never blocks.
 */
public boolean hasBufferedInput()
{
  for ( int i = zzMarkedPos ; i < zzEndRead ; i++ )
    if ( ! Character.isWhitespace( zzBuffer[i] ) )
      return true;

  return false;
}

private SourcePosition sourcePosition()
{
    return new SourcePosition( 
        getLine(),
        getColumn(),
        _filename );
}

%}

%states NESTED_COMMENT

dquote = "\""

intraline_whitespace =
  [ \t]

whitespace =
  {intraline_whitespace} |
  {line_ending}

vertical_line =
  "|"

/* Matches end of line in a system independent and unicode compliant way.  This
 * expression is from the JFlex manual. */
line_ending = \r|\n|\r\n|\u2028|\u2029|\u000B|\u000C|\u0085

//
// Comments.
//

SINGLE_LINE_COMMENT =
  ";" .*
  
NC_BEGIN =
  "#|"

NC_END =
  "|#"

DATUM_COMMENT =
  "#;"

//
// Directives
//
directive =
  "#!fold-case" |
  "#!no-fold-case"

atmosphere = 
  {whitespace} |
  {SINGLE_LINE_COMMENT} |
  {directive}

INTERTOKEN_SPACE =
  {atmosphere}+

IDENTIFIER = 
  {initial}({subsequent})* |
  {vertical_line} {symbol_element}* {vertical_line} |
  {peculiar_identifier}

initial =
  {letter} |
  {specialinitial}

letter =
  [a-zA-Z]

specialinitial =
  [\!\$\%\&\*\/\:\<\=\>\?\^\_\~]

subsequent = 
  {initial} | 
  {digit} |
  {special_subsequent}

digit =
  [0-9]

// r7rs - extended to support also uppercase digits.
hex_digit =
  {digit} |
  [a-fA-F]

special_subsequent = 
  {sign} | 
  "." | 
  "@"

inline_hex_escape =
  "\\" "x" {unicode_scalar_value} ";"

hex_scalar_value =
  {hex_digit}+

// A hex number in the range of the unicode scalar values, i.e. 0 to 10FFFF
// without the surrogates D800 to DFFF.  Leading zeros are allowed.
unicode_scalar_value =
  "0"* (
    [0-9a-cA-CeEfF] [0-9a-fA-F]{0,3} |
    [dD] [0-9a-fA-F]{0,2} |
    [dD] [0-7] [0-9a-fA-F]{2} |
    [1-9a-fA-F] [0-9a-fA-F]{4} |
    "10" [0-9a-fA-F]{4}
  )

mnemonic_escape = \\a |
  \\b |
  \\t |
  \\n |
  \\r

peculiar_identifier =
  {sign} |
  {sign} {sign_subsequent} {subsequent}* |
  {sign} \. {dot_subsequent} {subsequent}* |
  \. {dot_subsequent} {subsequent}*

dot_subsequent = sign_subsequent |
  "."

sign_subsequent =
  {initial} |
  {sign} |
  "@"

DOT = "."

symbol_element =
  [^\|\\] |
  {inline_hex_escape} |
  {mnemonic_escape} |
  \\\|


BOOLEAN =
  "#t" | "#f" | "#true" | "#false" | 
  "#T" | "#F" | "#TRUE" | "#FALSE"

//
// Characters
//

char_prefix =
  "#\\"

CHARACTER =
  {char_prefix} . 

CHARACTER_HEX =
  {char_prefix} "x" {hex_scalar_value}

// Character names are dynamically checked in the rule.
CHARACTER_NAME =
  {char_prefix} {letter}{letter}+ 

//
// Strings
//
STRING =
  {dquote} ({stringelement})* {dquote}

stringelement =
  [^\"\\] |
  {mnemonic_escape} |
  "\\\"" |
  "\\\\" |
  "\\|" |
  "\\" {intraline_whitespace}* {string_line_ending} {intraline_whitespace}* |
  {inline_hex_escape}

// r7rs line endings as allowed in a string line continuation.
string_line_ending = \r\n | \r | \n

//
// Bytevector.
//
START_BYTEVECTOR =
  "#u8("

//
// Numbers.
//

exponent_marker = [eE]
sign = "+" | "-"
exactness = "#i" | "#e"
radix_2 = "#b"
radix_8 = "#o"
radix_10 = "#d"
radix_16 = "#x"
digit_2  = "0" | "1"
digit_8  = {digit_2}  | "2" | "3" | "4" | "5" | "6" | "7"
digit_10 = {digit_8}  | "8" | "9"
digit_16 = {digit_10} | [aA] | [bB] | [cC] | [dD] | [eE] | [fF]

suffix = {exponent_marker} {sign}? {digit_10}+

prefix_2 =
  {radix_2} {exactness}? |
  {exactness}? {radix_2}
prefix_8 =
  {radix_8} {exactness}? |
  {exactness}? {radix_8}
prefix_10 =
  {radix_10} {exactness}? |
  {exactness}? {radix_10} |
  {exactness}
prefix_16 =
  {radix_16} {exactness}? |
  {exactness}? {radix_16}

uinteger_2 =
  {digit_2}+
uinteger_8 =
  {digit_8}+
uinteger_10 =
  {digit_10}+
uinteger_16 =
  {digit_16}+

integer_2 =
  {prefix_2} {sign}? {uinteger_2}
integer_8 =
  {prefix_8} {sign}?{uinteger_8}
integer_10 =
  {prefix_10}? {sign}? {uinteger_10}
integer_16 =
  {prefix_16} {sign}? {uinteger_16}

INTEGER =
  {integer_2} |
  {integer_8} |
  {integer_10} |
  {integer_16}

decimal_10 =
  {uinteger_10} {suffix} |
  {sign}? {uinteger_10}? \. {uinteger_10} {suffix}? |
  {sign}? {uinteger_10} \. {uinteger_10}? {suffix}?

REAL =
  {exactness}? {decimal_10}

STARTLIST =
  "("

STARTARRAY =
  "#("

END =
  ")"

QUOTE =
  "'"

QUASIQUOTE =
  "`"

UNQUOTE =
  ","

UNQUOTE_SPLICING =
  ",@"

LABEL = "#" {uinteger_10} "="
LABEL_REFERENCE = "#" {uinteger_10} "#"

%%

<YYINITIAL> {
  {IDENTIFIER} {
    var name = yytext();
    // Identifiers in vertical lines: Remove the lines and resolve the
    // escapes.  The scanner has already validated the escapes.
    if ( name.startsWith( "|" ) )
      name = SchemeString.scUnescape( name.substring( 1, name.length()-1 ) );
    return new Token( Tk.Symbol, name, sourcePosition() );
  }

  {DOT} {
    return new Token( Tk.Dot, sourcePosition() );
  }

  {BOOLEAN} {
    return new Token(
     yytext().toLowerCase().startsWith( "#t" ), sourcePosition() );
  }

  {CHARACTER} {
    return new Token( yycharat( 2 ), sourcePosition() );
  }

  {CHARACTER_HEX} {
    // Remove prefix '#\x'.
    String matched = yytext().substring( 3 );

    try 
    {
      var value = Integer.parseInt( matched, 16 );

      // Surrogates are not unicode scalar values.
      if ( value >= 0 && value <= 0xffff && ( value < 0xd800 || value > 0xdfff ) )
        return new Token( (char)value, sourcePosition() );
    }
    catch ( Exception e )
    {
    }
    
    throw Raise.mScanUnexpectedChar( sourcePosition(), yytext() );
  }

  {CHARACTER_NAME} {
    // Remove prefix '#\'.
    String matched = yytext().substring( 2 );

    switch ( matched )
    {
      case "alarm":
        return new Token( (char)0x07, sourcePosition() );
      case "backspace":
        return new Token( (char)0x08, sourcePosition() );
      case "delete":
        return new Token( (char)0x7f, sourcePosition() );
      case "escape":
        return new Token( (char)0x1b, sourcePosition() );
      case "newline":
        return new Token( (char)0x0a, sourcePosition() );
      case "null":
        return new Token( (char)0x00, sourcePosition() );
      case "return":
        return new Token( (char)0x0d, sourcePosition() );
      case "space":
        return new Token( ' ', sourcePosition() );
      case "tab":
        return new Token( '\t', sourcePosition() );
      default:
        throw Raise.mScanUnexpectedChar( sourcePosition(), yytext() );
    }
  }

  {LABEL} {
    var number = yytext();
   
    return new Token( 
        Tk.Label,
        Number.make( Long.parseLong( number.substring( 1, number.length()-1 ) ) ),
        sourcePosition() );
  }

  {LABEL_REFERENCE} {
    var number = yytext();
   
    return new Token( 
        Tk.LabelReference,
        Number.make( Long.parseLong( number.substring( 1, number.length()-1 ) ) ),
        sourcePosition() );
  }

  {START_BYTEVECTOR} {
    return new Token( Tk.Bytevector, sourcePosition() );
  }

  {STRING} {
    // Remove the double quotes.
    String image = yytext();
    String noQuote = image.substring( 1, image.length()-1 );
    return new Token( Tk.String, noQuote, sourcePosition() );
  }

  {INTEGER} {
    var matched = yytext();
    
    boolean inexact = matched.contains( "#i" );
    boolean exact = matched.contains( "#e" );

    if ( inexact )
        matched = matched.replace( "#i", "" );
    if ( exact )
        matched = matched.replace( "#e", "" );

    if ( inexact && exact )
        throw Raise.mInternalError(
            sourcePosition(),
            "inexact && exact", yytext() );

    if ( ! exact && ! inexact )
        // Default is exact.
    	exact = true;
    else if ( inexact )
        exact = false;

    boolean r2 = matched.contains( "#b" );
    boolean r8 = matched.contains( "#o" );
    boolean r10 = matched.contains( "#d" );
    boolean r16 = matched.contains( "#x" );

    int radix = 10;

    if ( r2 )
    {
        matched = matched.replace( "#b", "" );
        radix = 2;
    }
    else if ( r8 ) 
    {
        matched = matched.replace( "#o", "" );
        radix = 8;
    }
    else if ( r10 )
    {
        matched = matched.replace( "#d", "" );
        radix = 10;
    }
    else if ( r16 )
    {
        matched = matched.replace( "#x", "" );
        radix = 16;
    }

    try
    {
        return new Token(
            Number.make( Long.parseLong( matched, radix ), exact ),
            sourcePosition() );
    }
    catch ( NumberFormatException e )
    {
        throw Raise.mInternalError(
            sourcePosition(),
            e.getMessage() );
    }
  }

  {REAL} {
    var matched = yytext();
    
    boolean inexact = matched.contains( "#i" );
    boolean exact = matched.contains( "#e" );

    if ( inexact )
        matched = matched.replace( "#i", "" );
    if ( exact )
        matched = matched.replace( "#e", "" );

    if ( inexact && exact )
        throw Raise.mInternalError(
            sourcePosition(),
            "inexact && exact", yytext() );

    if ( ! exact && ! inexact )
        // Default is inexact.
    	exact = false;
    else if ( inexact )
        exact = false;

    try
    {
        return new Token(
            Number.make( Double.parseDouble( matched ), exact ),
            sourcePosition() );
    }
    catch ( NumberFormatException e )
    {
        throw Raise.mInternalError(
            sourcePosition(),
            e );
    }
  }

  {STARTLIST} {
    return new Token( Tk.List, sourcePosition() );
  }

  {STARTARRAY} {
    return new Token( Tk.Array, sourcePosition() );
  }

  {END} {
    return new Token( Tk.End, sourcePosition() );
  }

  {QUOTE} {
    return new Token( Tk.Quote, sourcePosition() );
  }
  {QUASIQUOTE} {
    return new Token( Tk.QuasiQuote, sourcePosition() );
  }
  {UNQUOTE} {
    return new Token( Tk.Unquote, sourcePosition() );
  }
  {UNQUOTE_SPLICING} {
    return new Token( Tk.UnquoteSplicing, sourcePosition() );
  }

  {SINGLE_LINE_COMMENT} { /* ignore */ }

  {INTERTOKEN_SPACE} {/* ignore */}

  {NC_BEGIN} {
    yybegin( NESTED_COMMENT );
    commentNestCount++;
  }

  {DATUM_COMMENT} {
      _parser.parseDatum();
  }

  /*
   * Error rules
   */

  // Catch unterminated strings.  This must precede the invalid escape rule
  // since JFlex resolves matches of equal length by rule order.
  \"({stringelement})*"\\"? {
    throw Raise.mScanUnbalancedQuote( sourcePosition() );
  }

  // Catch invalid escape sequences in strings, i.e. a backslash that does not
  // start a valid escape.
  \"({stringelement})*"\\"[^] {
    var text = yytext();
    throw Raise.mScanUnexpectedChar(
        sourcePosition(),
        text.substring( text.length() - 2 ) );
  }

  // Catch unmatched characters.
  . {
    throw Raise.mScanUnexpectedChar( 
        sourcePosition(),
        yytext() );
  }

  // Catch unmatched nested comments.  An NC_END token must never
  // be visible in YYINITIAL.
  {NC_END} {
      throw Raise.mScanUnbalancedComment( sourcePosition() );
  }
  
  {LABEL} {INTERTOKEN_SPACE}? {LABEL_REFERENCE} {
    throw Raise.mSyntaxErrorF(
      SCANNER_NAME,
      yytext() + " @ " + sourcePosition() );
  }
}

<NESTED_COMMENT> {

  {NC_BEGIN} {
    commentNestCount++;
  }

  {NC_END} {
    commentNestCount--;

    if ( commentNestCount == 0 )
      yybegin( YYINITIAL );
    else if ( commentNestCount > 0 )
      ;
    else
      throw Raise.mScanUnbalancedComment( sourcePosition() );
  }

  /* The first pattern consumes everything but the characters
   * '|' and '#' that appear in a nested comment start- or end-
   * token.
   * Pattern two and three consume a single of these characters,
   * respectively.
   *
   * This works since pattern matching is greedy.
   */
  ([^\|\#])+ | "#" | "|" {
    // Ignore.
  }
}

<<EOF>> {
  if ( commentNestCount > 0 )
      throw Raise.mScanUnbalancedComment( sourcePosition() );

  return new Token( Tk.Eof, sourcePosition() );
}
