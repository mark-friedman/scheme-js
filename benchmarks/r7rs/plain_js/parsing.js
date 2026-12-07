/** `parsing` (`src/parsing.scm`) in plain JavaScript, translated as `README.md` says. */
//
// Translated from a program that carries this notice:
//
//   Copyright 2006 William D Clinger.
//
//   Permission to copy this software, in whole or in part, to use this
//   software for any lawful purpose, and to redistribute this software
//   is granted subject to the restriction that all copies made of this
//   software must include this copyright notice in full.
//
//   I also request that you send me a copy of any improvements that you
//   make to this software so that they may be incorporated within it to
//   the benefit of the Scheme community.
//
// The Scheme's procedures in the state machine and the parser call each other in tail position;
// here those calls stay calls. They nest only as deep as one token's scan (each comment line before
// a token adds two to four frames) and one datum's nesting, so they stay shallow.
(globalThis.PLAIN_JS_KERNELS ??= {}).parsing = (read) => {
  const { hide, equal, cons, reverse, toArray, memq, intern, datum, readFile, EOF } = PlainScheme;

  // ---------------------------------------------------------------------------
  // Library procedures the program calls that scheme.js lacks
  // ---------------------------------------------------------------------------

  /**
   * An input port over a file's text: the text, read whole as the port opens,
   * and the position of the next character. The program calls only `read-char`
   * on it.
   */
  class InputPort {
    /** @param {string} text - The file's text. */
    constructor(text) {
      this.text = text;
      this.pos = 0;
    }

    /**
     * `read-char`.
     * @returns {string|object} The next character, or `EOF` at the end.
     */
    readChar() {
      return this.pos < this.text.length ? this.text[this.pos++] : EOF;
    }
  }

  // `call-with-input-file`: the file's text, read where the port opens, as a port given to `proc`.
  const callWithInputFile = (name, proc) => proc(new InputPort(readFile(name)));

  // `list->string`: the characters appended in a loop, as `README.md` says a string made from
  // characters is.
  const listToString = (list) => {
    let s = '';
    for (; list !== null; list = list.cdr) s += list.car;
    return s;
  };

  // `char-whitespace?`: Unicode's White_Space, the ASCII ones compared first.
  const isWhitespace = (c) => c === ' ' || c === '\n' || c === '\t' || c === '\r' || c === '\f' || c === '\v'
    || (c.charCodeAt(0) > 127 && /[\x85\xa0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]/.test(c));

  // ---------------------------------------------------------------------------
  // Quoted constants, built once as the program loads; each `$` and its text
  // ---------------------------------------------------------------------------

  const $z1 = intern('z1');
  const $eof = intern('eof');
  const $backquote = intern('backquote');
  const $quote = intern('quote');
  const $rparen = intern('rparen');
  const $lparen = intern('lparen');
  const $period = intern('period');
  const $id = intern('id');
  const $number = intern('number');
  const $string = intern('string');
  const $character = intern('character');
  const $boolean = intern('boolean');
  const $vecstart = intern('vecstart');
  const $comma = intern('comma');
  const $splicing = intern('splicing');
  const $quasiquote = intern('quasiquote');
  const $unquote = intern('unquote');
  const $unquoteSplicing = intern('unquote-splicing');

  // accept's kinds of token that carry a value.
  const $valueKinds = datum('(boolean character id number string)');

  // What the parser's procedures give parse-error: `$n` the nonterminal, `$e` the terminals expected.
  const $nDatum = intern('<datum>');
  const $eDatum = datum('(backquote boolean character comma id lparen number quote splicing string vecstart)');
  const $nSimpleDatum = intern('<simple-datum>');
  const $eSimpleDatum = datum('(boolean character id number string)');
  const $nSymbol = intern('<symbol>');
  const $eSymbol = datum('(id)');
  const $nCompoundDatum = intern('<compound-datum>');
  const $eCompoundDatum = datum('(backquote comma lparen quote splicing vecstart)');
  const $nList = intern('<list>');
  const $eList = datum('(backquote comma lparen quote splicing)');
  const $nList2 = intern('<list2>');
  const $eList2 = datum('(backquote boolean character comma id lparen number quote rparen splicing string vecstart)');
  const $nList3 = intern('<list3>');
  const $eList3 = datum(
    '(backquote boolean character comma id lparen number period quote rparen splicing string vecstart)'
  );
  const $nList4 = intern('<list4>');
  const $eList4Rparen = datum('(rparen)');
  const $eList4 = datum('(period rparen)');
  const $nAbbreviation = intern('<abbreviation>');
  const $eAbbreviation = datum('(backquote comma quote splicing)');
  const $nAbbrevPrefix = intern('<abbrev-prefix>');
  const $eAbbrevPrefix = datum('(backquote comma quote splicing)');
  const $nVector = intern('<vector>');
  const $eVectorRparen = datum('(rparen)');
  const $eVector = datum('(vecstart)');
  const $nData = intern('<data>');
  const $eData = datum(
    '(backquote boolean character comma id lparen number period quote rparen splicing string vecstart)'
  );

  // ---------------------------------------------------------------------------
  // The program
  // ---------------------------------------------------------------------------

  // `(parsing-benchmark . rest)`: its rest parameter is JavaScript's, an array.
  function parsingBenchmark(...rest) {
    const n = rest.length === 0 ? 1000 : rest[0];
    const input = rest.length === 0 || rest.length === 1 ? 'nboyer.sch' : rest[1];
    const inputString = readFileAsString(input);
    // The named `let`, a loop.
    let i = 0;
    let result = false;
    while (i !== n) {
      result = parseString(inputString);
      i = i + 1;
    }
    return result;
  }

  function readFileAsString(name) {
    return callWithInputFile(name, (port) => {
      // The `do`, a loop.
      let x = port.readChar();
      let chars = null;
      while (x !== EOF) {
        chars = cons(x, chars);
        x = port.readChar();
      }
      return listToString(reverse(chars));
    });
  }

  // The parser used for benchmarking.
  //
  // Given a string containing Scheme code, parses the entire string and returns
  // the last <datum> read from the string.
  function parseString(inputString) {
    // Constants and local variables.

    // Any character that doesn't appear within nboyer.sch (or the input file, if different) can be
    // used to represent end-of-file.
    const eof = '~';

    // length of longest token allowed (this allows static allocation in C)
    const maxTokenSize = 1024;

    // Encodings of error messages.
    const errLongToken = 1; // extremely long token
    const errincompletetoken = 2; // any lexical error, really
    const errLexGenBug = 3; // can't happen

    // State for one-token buffering in lexical analyzer.
    let kindOfNextToken = $z1; // valid iff nextTokenIsReady
    let nextTokenIsReady = false;

    let tokenValue = ''; // string associated with current token

    const totalErrors = 0; // errors so far
    let lineNumber = 1; // rudimentary source code location
    const lineNumberOfLastError = 0; // ditto

    // A string buffer for the characters of the current token: `make-string` with no fill, an
    // array of one-character strings whose contents are unspecified. It is filled with spaces, as
    // this implementation's `make-string` fills a string given no fill, so that it has no holes.
    const stringAccumulator = new Array(maxTokenSize).fill(' ');

    // Number of characters in stringAccumulator.
    let stringAccumulatorLength = 0;

    // A single character of buffering. nextCharacter is valid iff nextCharacterIsReady.
    let nextCharacter = ' ';
    let nextCharacterIsReady = false;

    // Index of next character to be read from inputString.
    let inputIndex = 0;

    const inputLength = inputString.length;

    // -------------------------------------------------------------------------
    // LexGen generated the code for the state machine. A state that goes on to
    // itself in tail position is a loop.
    // -------------------------------------------------------------------------

    function scanner0() {
      // The named `let`, a loop.
      for (let c = scanchar(); isWhitespace(c); c = scanchar()) {
        consumechar();
        stringAccumulatorLength = 0;
      }
      const c = scanchar();
      return c === eof ? accept($eof) : state0(c);
    }

    function state0(c) {
      switch (c) {
        case '`': consumechar(); return accept($backquote);
        case "'": consumechar(); return accept($quote);
        case ')': consumechar(); return accept($rparen);
        case '(': consumechar(); return accept($lparen);
        case ';': consumechar(); return state29(scanchar());
        case '+': case '-': consumechar(); return state28(scanchar());
        case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
          consumechar();
          return state27(scanchar());
        case '.': consumechar(); return state16(scanchar());
        case 'a': case 'b': case 'c': case 'd': case 'e': case 'f': case 'g': case 'h': case 'i': case 'j':
        case 'k': case 'l': case 'm': case 'n': case 'o': case 'p': case 'q': case 'r': case 's': case 't':
        case 'u': case 'v': case 'w': case 'x': case 'y': case 'z': case 'A': case 'B': case 'C': case 'D':
        case 'E': case 'F': case 'G': case 'H': case 'I': case 'J': case 'K': case 'L': case 'M': case 'N':
        case 'O': case 'P': case 'Q': case 'R': case 'S': case 'T': case 'U': case 'V': case 'W': case 'X':
        case 'Y': case 'Z': case '!': case '$': case '%': case '&': case '*': case '/': case ':': case '<':
        case '=': case '>': case '?': case '^': case '_': case '~':
          consumechar();
          return state14(scanchar());
        case '#': consumechar(); return state13(scanchar());
        case '"': consumechar(); return state2(scanchar());
        case ',': consumechar(); return state1(scanchar());
        default:
          if (isWhitespace(c)) {
            consumechar();
            return state30(scanchar());
          }
          return scannererror(errincompletetoken);
      }
    }

    function state1(c) {
      switch (c) {
        case '@': consumechar(); return accept($splicing);
        default: return accept($comma);
      }
    }

    function state2(c) {
      for (;;) {
        switch (c) {
          case '"': consumechar(); return accept($string);
          default:
            if (isnotdoublequote(c)) {
              consumechar();
              c = scanchar();
              continue;
            }
            return scannererror(errincompletetoken);
        }
      }
    }

    function state3(c) {
      switch (c) {
        case 'n': consumechar(); return state8(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state4(c) {
      switch (c) {
        case 'i': consumechar(); return state3(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state5(c) {
      switch (c) {
        case 'l': consumechar(); return state4(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state6(c) {
      switch (c) {
        case 'w': consumechar(); return state5(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state7(c) {
      switch (c) {
        case 'e': consumechar(); return state6(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state8(c) {
      switch (c) {
        case 'e': consumechar(); return accept($character);
        default: return scannererror(errincompletetoken);
      }
    }

    function state9(c) {
      switch (c) {
        case 'c': consumechar(); return state8(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state10(c) {
      switch (c) {
        case 'a': consumechar(); return state9(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state11(c) {
      switch (c) {
        case 'p': consumechar(); return state10(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state12(c) {
      switch (c) {
        case 's': consumechar(); return state11(scanchar());
        case 'n': consumechar(); return state7(scanchar());
        default:
          // `(char? c)`: a character is a one-character string.
          if (typeof c === 'string') {
            consumechar();
            return accept($character);
          }
          return scannererror(errincompletetoken);
      }
    }

    function state13(c) {
      switch (c) {
        case '(': consumechar(); return accept($vecstart);
        case 't': case 'f': consumechar(); return accept($boolean);
        case '\\': consumechar(); return state12(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state14(c) {
      for (;;) {
        switch (c) {
          case 'a': case 'b': case 'c': case 'd': case 'e': case 'f': case 'g': case 'h': case 'i': case 'j':
          case 'k': case 'l': case 'm': case 'n': case 'o': case 'p': case 'q': case 'r': case 's': case 't':
          case 'u': case 'v': case 'w': case 'x': case 'y': case 'z': case 'A': case 'B': case 'C': case 'D':
          case 'E': case 'F': case 'G': case 'H': case 'I': case 'J': case 'K': case 'L': case 'M': case 'N':
          case 'O': case 'P': case 'Q': case 'R': case 'S': case 'T': case 'U': case 'V': case 'W': case 'X':
          case 'Y': case 'Z': case '!': case '$': case '%': case '&': case '*': case '/': case ':': case '<':
          case '=': case '>': case '?': case '^': case '_': case '~': case '0': case '1': case '2': case '3':
          case '4': case '5': case '6': case '7': case '8': case '9': case '+': case '-': case '.': case '@':
            consumechar();
            c = scanchar();
            continue;
          default:
            return accept($id);
        }
      }
    }

    function state15(c) {
      switch (c) {
        case '.': consumechar(); return accept($id);
        default: return scannererror(errincompletetoken);
      }
    }

    function state16(c) {
      switch (c) {
        case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
          consumechar();
          return state18(scanchar());
        case '.': consumechar(); return state15(scanchar());
        default: return accept($period);
      }
    }

    function state17(c) {
      switch (c) {
        case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
          consumechar();
          return state18(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state18(c) {
      for (;;) {
        switch (c) {
          case 'e': case 's': case 'f': case 'd': case 'l':
            consumechar();
            return state22(scanchar());
          case '#': consumechar(); return state19(scanchar());
          case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
            consumechar();
            c = scanchar();
            continue;
          default: return accept($number);
        }
      }
    }

    function state19(c) {
      for (;;) {
        switch (c) {
          case 'e': case 's': case 'f': case 'd': case 'l':
            consumechar();
            return state22(scanchar());
          case '#':
            consumechar();
            c = scanchar();
            continue;
          default: return accept($number);
        }
      }
    }

    function state20(c) {
      for (;;) {
        switch (c) {
          case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
            consumechar();
            c = scanchar();
            continue;
          default: return accept($number);
        }
      }
    }

    function state21(c) {
      switch (c) {
        case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
          consumechar();
          return state20(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state22(c) {
      switch (c) {
        case '+': case '-': consumechar(); return state21(scanchar());
        case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
          consumechar();
          return state20(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state23(c) {
      for (;;) {
        switch (c) {
          case '#':
            consumechar();
            c = scanchar();
            continue;
          default: return accept($number);
        }
      }
    }

    function state24(c) {
      for (;;) {
        switch (c) {
          case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
            consumechar();
            c = scanchar();
            continue;
          case '#': consumechar(); return state23(scanchar());
          default: return accept($number);
        }
      }
    }

    function state25(c) {
      switch (c) {
        case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
          consumechar();
          return state24(scanchar());
        default: return scannererror(errincompletetoken);
      }
    }

    function state26(c) {
      for (;;) {
        switch (c) {
          case '#':
            consumechar();
            c = scanchar();
            continue;
          case '/': consumechar(); return state25(scanchar());
          case 'e': case 's': case 'f': case 'd': case 'l':
            consumechar();
            return state22(scanchar());
          case '.': consumechar(); return state19(scanchar());
          default: return accept($number);
        }
      }
    }

    function state27(c) {
      for (;;) {
        switch (c) {
          case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
            consumechar();
            c = scanchar();
            continue;
          case '#': consumechar(); return state26(scanchar());
          case '/': consumechar(); return state25(scanchar());
          case 'e': case 's': case 'f': case 'd': case 'l':
            consumechar();
            return state22(scanchar());
          case '.': consumechar(); return state18(scanchar());
          default: return accept($number);
        }
      }
    }

    function state28(c) {
      switch (c) {
        case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
          consumechar();
          return state27(scanchar());
        case '.': consumechar(); return state17(scanchar());
        default: return accept($id);
      }
    }

    function state29(c) {
      for (;;) {
        switch (c) {
          case '\n':
            consumechar();
            stringAccumulatorLength = 0;
            return state0(scanchar());
          default:
            if (isnotnewline(c)) {
              consumechar();
              c = scanchar();
              continue;
            }
            return scannererror(errincompletetoken);
        }
      }
    }

    // The states from here on are `case`s with only an `else`: their bodies.

    function state30(c) {
      while (isWhitespace(c)) {
        consumechar();
        c = scanchar();
      }
      stringAccumulatorLength = 0;
      return state0(scanchar());
    }

    function state31(c) {
      stringAccumulatorLength = 0;
      return state0(scanchar());
    }

    function state32(c) { return accept($id); }
    function state33(c) { return accept($boolean); }
    function state34(c) { return accept($character); }
    function state35(c) { return accept($vecstart); }
    function state36(c) { return accept($string); }
    function state37(c) { return accept($lparen); }
    function state38(c) { return accept($rparen); }
    function state39(c) { return accept($quote); }
    function state40(c) { return accept($backquote); }
    function state41(c) { return accept($splicing); }

    // -------------------------------------------------------------------------
    // ParseGen generated the code for the strong LL(1) parser.
    // -------------------------------------------------------------------------

    function parseDatum() {
      switch (nextToken()) {
        case $splicing: case $comma: case $backquote: case $quote: case $lparen: case $vecstart: {
          const ast1 = parseCompoundDatum();
          return identity(ast1);
        }
        case $boolean: case $number: case $character: case $string: case $id: {
          const ast1 = parseSimpleDatum();
          return identity(ast1);
        }
        default:
          return parseError($nDatum, $eDatum);
      }
    }

    function parseSimpleDatum() {
      switch (nextToken()) {
        case $id: {
          const ast1 = parseSymbol();
          return identity(ast1);
        }
        case $string: consumeToken(); return makeString();
        case $character: consumeToken(); return makeChar();
        case $number: consumeToken(); return makeNum();
        case $boolean: consumeToken(); return makeBool();
        default:
          return parseError($nSimpleDatum, $eSimpleDatum);
      }
    }

    function parseSymbol() {
      switch (nextToken()) {
        case $id: consumeToken(); return makeSym();
        default: return parseError($nSymbol, $eSymbol);
      }
    }

    function parseCompoundDatum() {
      switch (nextToken()) {
        case $vecstart: {
          const ast1 = parseVector();
          return identity(ast1);
        }
        case $lparen: case $quote: case $backquote: case $comma: case $splicing: {
          const ast1 = parseList();
          return identity(ast1);
        }
        default:
          return parseError($nCompoundDatum, $eCompoundDatum);
      }
    }

    function parseList() {
      switch (nextToken()) {
        case $splicing: case $comma: case $backquote: case $quote: {
          const ast1 = parseAbbreviation();
          return identity(ast1);
        }
        case $lparen: {
          consumeToken();
          const ast1 = parseList2();
          return identity(ast1);
        }
        default:
          return parseError($nList, $eList);
      }
    }

    function parseList2() {
      switch (nextToken()) {
        case $id: case $string: case $character: case $number: case $boolean: case $vecstart:
        case $lparen: case $quote: case $backquote: case $comma: case $splicing: {
          const ast1 = parseDatum();
          const ast2 = parseList3();
          return cons(ast1, ast2);
        }
        case $rparen: consumeToken(); return emptyList();
        default:
          return parseError($nList2, $eList2);
      }
    }

    function parseList3() {
      switch (nextToken()) {
        case $rparen: case $period: case $splicing: case $comma: case $backquote: case $quote:
        case $lparen: case $vecstart: case $boolean: case $number: case $character: case $string:
        case $id: {
          const ast1 = parseData();
          const ast2 = parseList4();
          return pseudoAppend(ast1, ast2);
        }
        default:
          return parseError($nList3, $eList3);
      }
    }

    function parseList4() {
      switch (nextToken()) {
        case $period: {
          consumeToken();
          const ast1 = parseDatum();
          if (nextToken() === $rparen) {
            consumeToken();
            return identity(ast1);
          }
          return parseError($nList4, $eList4Rparen);
        }
        case $rparen: consumeToken(); return emptyList();
        default: return parseError($nList4, $eList4);
      }
    }

    function parseAbbreviation() {
      switch (nextToken()) {
        case $quote: case $backquote: case $comma: case $splicing: {
          const ast1 = parseAbbrevPrefix();
          const ast2 = parseDatum();
          return cons(ast1, cons(ast2, null));
        }
        default:
          return parseError($nAbbreviation, $eAbbreviation);
      }
    }

    function parseAbbrevPrefix() {
      switch (nextToken()) {
        case $splicing: consumeToken(); return symSplicing();
        case $comma: consumeToken(); return symUnquote();
        case $backquote: consumeToken(); return symBackquote();
        case $quote: consumeToken(); return symQuote();
        default:
          return parseError($nAbbrevPrefix, $eAbbrevPrefix);
      }
    }

    function parseVector() {
      switch (nextToken()) {
        case $vecstart: {
          consumeToken();
          const ast1 = parseData();
          if (nextToken() === $rparen) {
            consumeToken();
            return list2vector(ast1);
          }
          return parseError($nVector, $eVectorRparen);
        }
        default: return parseError($nVector, $eVector);
      }
    }

    function parseData() {
      switch (nextToken()) {
        case $id: case $string: case $character: case $number: case $boolean: case $vecstart:
        case $lparen: case $quote: case $backquote: case $comma: case $splicing: {
          const ast1 = parseDatum();
          const ast2 = parseData();
          return cons(ast1, ast2);
        }
        case $rparen: case $period: return emptyList();
        default:
          return parseError($nData, $eData);
      }
    }

    // -------------------------------------------------------------------------
    // Help predicates used by the lexical analyzer's state machine.
    // -------------------------------------------------------------------------

    function isnotdoublequote(c) { return c !== '"'; }
    function isnotnewline(c) { return c !== '\n'; }

    // -------------------------------------------------------------------------
    // Lexical analyzer: adapted from the quirk23 lexical analyzer written by
    // Will Clinger for a compiler course.
    // -------------------------------------------------------------------------

    // nextToken and consumeToken are called by the parser.

    // Returns the current token.
    function nextToken() {
      if (nextTokenIsReady) return kindOfNextToken;
      stringAccumulatorLength = 0;
      return scanner0();
    }

    // Consumes the current token.
    function consumeToken() {
      nextTokenIsReady = false;
    }

    // Called by the lexical analyzer's state machine. `error` does not return, so the Scheme's
    // resetting of the buffers and its call of next-token after it never run, and are left out.
    function scannererror(msg) {
      const msgtxt = msg === errLongToken
        ? 'Amazingly long token'
        : msg === errincompletetoken
          ? 'in line '
          : msg === errLexGenBug
            ? 'Bug in lexical analyzer (generated)'
            : 'Bug in lexical analyzer';
      throw new Error(`Lexical Error: ${msgtxt} ${lineNumber}`);
    }

    // Accepts a token of the given kind, returning that kind.
    //
    // For some kinds of tokens, a value for the token must also be recorded in tokenValue.
    function accept(t) {
      if (memq(t, $valueKinds) !== false) {
        // `substring` of a string kept as an array: its characters appended in a loop.
        let value = '';
        for (let k = 0; k < stringAccumulatorLength; k++) value += stringAccumulator[k];
        tokenValue = value;
      }
      kindOfNextToken = t;
      nextTokenIsReady = true;
      return t;
    }

    // -------------------------------------------------------------------------
    // Character i/o, so to speak. Uses the inputString as input.
    // -------------------------------------------------------------------------

    // Returns the current character from the input. It calls itself only in tail position: a loop.
    function scanchar() {
      for (;;) {
        if (nextCharacterIsReady) return nextCharacter;
        if (inputIndex < inputLength) {
          nextCharacter = inputString[inputIndex];
          inputIndex = inputIndex + 1;
        } else {
          nextCharacter = eof;
        }
        nextCharacterIsReady = true;
        // For debugging, change false to true below.
        if (false) console.log(nextCharacter);
      }
    }

    // Consumes the current character, and returns the next.
    function consumechar() {
      if (!nextCharacterIsReady) scanchar();
      if (stringAccumulatorLength < maxTokenSize) {
        nextCharacterIsReady = false;
        if (nextCharacter === '\n') lineNumber = lineNumber + 1;
        stringAccumulator[stringAccumulatorLength] = nextCharacter;
        stringAccumulatorLength = stringAccumulatorLength + 1;
      } else {
        scannererror(errLongToken);
      }
    }

    // -------------------------------------------------------------------------
    // Action procedures called by the parser.
    // -------------------------------------------------------------------------

    function emptyList() { return null; }

    function identity(x) { return x; }

    function list2vector(vals) { return toArray(vals); }

    function makeBool() { return tokenValue === '#t'; }

    function makeChar() { return tokenValue[0]; }

    // `string->number`, JavaScript's `Number`: the file's numbers are decimal integers.
    function makeNum() { return Number(tokenValue); }

    function makeString() {
      // Must strip off outer double quotes.
      // Ought to process escape characters also, but we won't.
      return tokenValue.substring(1, tokenValue.length - 1);
    }

    function makeSym() { return intern(tokenValue); }

    // Like append, but allows the last argument to be a non-list.
    function pseudoAppend(vals, terminus) {
      return vals === null ? terminus : cons(vals.car, pseudoAppend(vals.cdr, terminus));
    }

    function symBackquote() { return $quasiquote; }
    function symQuote() { return $quote; }
    function symSplicing() { return $unquoteSplicing; }
    function symUnquote() { return $unquote; }

    // -------------------------------------------------------------------------
    // Error procedure called by the parser. As a hack, this error procedure
    // recovers from end-of-file.
    // -------------------------------------------------------------------------

    function parseError(nonterminal, expectedTerminals) {
      if ($eof === nextToken()) return $eof;
      console.log(`Syntax error in line ${lineNumber} while parsing a ${nonterminal.name}`);
      console.log(`  Encountered a ${nextToken().name} while expecting something in`);
      console.log(`  (${toArray(expectedTerminals).map((t) => t.name).join(' ')})`);
      throw new Error('Syntax error');
    }

    // -------------------------------------------------------------------------
    // Parses repeatedly, returning the last <datum> parsed.
    // -------------------------------------------------------------------------

    // The `do`, a loop.
    let x = parseDatum();
    let y = $eof;
    while (x !== $eof) {
      y = x;
      x = parseDatum();
    }
    return y;
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `parsing:${count}`,
    // run-r7rs-benchmark runs the thunk once; the count is parse-string's.
    count: 1,
    thunk: () => parsingBenchmark(hide(count, count), hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
