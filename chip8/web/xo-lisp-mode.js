// XO-Lisp for CodeMirror: its Common Lisp mode colors the program, and this
// indents it, as Lisp is indented by hand and by Emacs. The mode there puts
// a line under the first argument or two columns in, and knows little more.
//
// What is kept, a line at a time, is the lists that are open: for each,
// where its bracket is, the word it begins with, where its first argument
// is if that is on the word's line, and how many arguments it has so far.
(function (CodeMirror) {
  // How many of a form's arguments come before its body. Those are put
  // four columns in if they begin a line, and the body two.
  const bodies = {
    defun: 2, defmacro: 2, lambda: 1, defstruct: 1, deftype: 2, defsprite: 1,
    defvar: 1, defparameter: 1, defconstant: 1,
    let: 1, 'let*': 1, flet: 1, labels: 1, macrolet: 1, 'symbol-macrolet': 1,
    when: 1, unless: 1, dolist: 1, dotimes: 1, do: 2, 'do*': 2,
    case: 1, ecase: 1, typecase: 1, etypecase: 1,
    block: 1, 'return-from': 1, 'multiple-value-bind': 2, 'destructuring-bind': 2,
    progn: 0, prog1: 1, loop: 0, tagbody: 0, 'unwind-protect': 1, 'eval-when': 1,
    'handler-case': 1, 'with-open-file': 1, asm: 0,
  };
  function bodyOf(word) {
    if (Object.prototype.hasOwnProperty.call(bodies, word)) return bodies[word];
    // A word that is not known, and begins as these do, has a body too.
    if (/^with-/.test(word)) return 1;
    if (/^def/.test(word)) return 2;
    return null;
  }

  CodeMirror.defineMode('xo-lisp', function (config) {
    const lisp = CodeMirror.getMode(config, 'commonlisp');
    const plain = lisp.startState().tokenize;
    return {
      startState() {
        return { lisp: lisp.startState(), open: [], line: 0 };
      },
      copyState(state) {
        return {
          lisp: CodeMirror.copyState(lisp, state.lisp),
          open: state.open.map((list) => ({ ...list })),
          line: state.line,
        };
      },
      token(stream, state) {
        if (stream.sol()) state.line += 1;
        const column = stream.column();
        const style = lisp.token(stream, state.lisp);
        const written = stream.current();
        if (!style || style === 'comment' || !written.trim()) return style;
        const top = state.open[state.open.length - 1];
        const opens = style === 'bracket' && /\($/.test(written);
        if (style === 'bracket' && !opens) {
          state.open.pop();
          return style;
        }
        // Whatever it is, it is one more thing in the list around it.
        if (top) {
          if (top.word === null) {
            // A list that begins with a list, a number or a string is one
            // of things, not a form.
            const name = /^(variable|keyword|atom)/.test(style) && !opens;
            top.word = name ? written.toLowerCase() : '';
            top.line = state.line;
          } else {
            if (top.first === null && top.line === state.line) top.first = column;
            top.count += 1;
          }
        }
        if (opens) {
          // Its bracket is the last character: before it may be a # or more.
          state.open.push({ start: column + written.length - 1, word: null, line: 0, first: null, count: 0 });
        }
        return style;
      },
      indent(state) {
        // A line inside a string or a long comment is left as it is.
        if (state.lisp.tokenize !== plain) return CodeMirror.Pass;
        const top = state.open[state.open.length - 1];
        if (!top) return 0;
        // Nothing in it yet, or a list of things: under its first.
        if (!top.word) return top.start + 1;
        const body = bodyOf(top.word);
        // A body that begins on the word's line is lined up with that.
        if (body === 0 && top.first !== null) return top.first;
        if (body !== null) return top.start + (top.count < body ? 4 : 2);
        // A call: under its first argument, if that is on the word's line.
        return top.first !== null ? top.first : top.start + 1;
      },
      closeBrackets: lisp.closeBrackets,
      lineComment: ';;',
      blockCommentStart: '#|',
      blockCommentEnd: '|#',
    };
  });
})(globalThis.CodeMirror);
