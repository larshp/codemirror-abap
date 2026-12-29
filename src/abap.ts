import CodeMirror from 'codemirror';
import 'codemirror/addon/runmode/runmode';
import {
  KEYWORDS,
  OPERATORS,
  COMMENT,
  STRING,
  NUMBER,
  KEYWORD,
  OPERATOR,
} from './constants';

interface Keywords {
  [key: string]: boolean;
}
type AbapMode = CodeMirror.Mode<object>;

type CheckMatchCallback = (input: string) => boolean;

export const abapMode = (): AbapMode => {
  const composeKeywords = (words: string[]): Keywords =>
    words.reduce(
      (result, word) => ({
        ...result,
        [word]: true,
      }),
      {},
    );

  const keywords = composeKeywords(KEYWORDS);

  const checkMatch = (
    stream: CodeMirror.StringStream,
    separators: string | string[],
    callback: CheckMatchCallback,
  ): boolean => {
    let next = stream.next();
    let back = 0;
    while (true) {
      if (!next) {
        break;
      } else if (separators.includes(next)) {
        stream.backUp(1);
        break;
      } else {
        back++;
      }
      next = stream.next();
    }

    const toCheck = stream.current().toUpperCase();
    const match = callback(toCheck);
    if (match === false) {
      stream.backUp(back);
    }
    return match;
  };

  const isKeyword = (stream: CodeMirror.StringStream): boolean => {
    const checkKeyword: CheckMatchCallback = (input: string) =>
      Object.prototype.propertyIsEnumerable.call(keywords, input);
    const KEYWORD_SEPARATORS = '(.,:; ';

    return checkMatch(stream, KEYWORD_SEPARATORS, checkKeyword);
  };

  const isOperator = (stream: CodeMirror.StringStream): boolean => {
    const checkOperator: CheckMatchCallback = (input: string) =>
      OPERATORS.includes(input);

    return checkMatch(stream, ' ', checkOperator);
  };

  return {
    token: (stream: CodeMirror.StringStream, state: { mode?: boolean }) => {
      if (stream.eatSpace()) {
        return null;
      }

      if (isKeyword(stream)) {
        return KEYWORD;
      } else if (stream.match(/^\d+( |\.|$)/, false)) {
        stream.match(/^\d+/);
        return NUMBER;
      } else if (stream.match(/^##\w+/)) {
        // pragmas
        return COMMENT;
      }

      const char = stream.next();
      let peek = stream.peek();
      if (peek === undefined) {
        peek = '';
      }

      if ((char === '*' && stream.column() === 0) || char === '"') {
        stream.skipToEnd();
        return COMMENT;
      } else if (char === "/" && peek === "/") {
        // Double slash comments in CDS views
        stream.skipToEnd();
        return COMMENT;
      } else if (isOperator(stream)) {
        return OPERATOR;
      } else if (char === "'") {
        let next;
        next = '';
        while (next !== undefined) {
          if (next === "'") {
            state.mode = false;
            break;
          }
          next = stream.next();
        }
        return STRING;
      } else if (char === '|') {
        let next;
        next = '';
        while (next !== undefined) {
          if (next === '|') {
            state.mode = false;
            break;
          }
          next = stream.next();
        }
        return STRING;
      } else {
        stream.eatWhile(/(\w|<|>)/);
        return null;
      }
    },

    startState: () => ({
      mode: false,
    }),
  };
};

// eslint-disable-next-line @typescript-eslint/no-explicit-any -- Support CodeMirror with or without the modeInfo addon.
export const initAbapMode = (codemirror: any): void => {
  codemirror.defineMode('abap', abapMode);
  codemirror.defineMIME('text/abap', 'abap');
  const mimeType = {
    name: 'ABAP',
    mime: 'text/abap',
    mode: 'abap',
    ext: ['abap'],
  };

  /* istanbul ignore next */
  if (codemirror.modeInfo && codemirror.modeInfo.push) {
    codemirror.modeInfo.push(mimeType);
  } else if (!codemirror.modeInfo) {
    codemirror.modeInfo = [mimeType];
  }

  return codemirror;
};

// automatically initialize the mode
/* istanbul ignore next */
((mod) => {
  // Plain browser
  if (window && window.CodeMirror) {
    mod(window.CodeMirror);
  } else if (CodeMirror) {
    mod(CodeMirror);
  } else if (typeof exports === 'object' && typeof module === 'object')
    // CommonJS
    try {
      // eslint-disable-next-line @typescript-eslint/no-require-imports -- CommonJS fallback for the UMD wrapper.
      mod(require('../../codemirror/lib/codemirror'));
    } catch {
      console.log('CodeMirror module not found.');
    }
  // @ts-expect-error The optional AMD loader is supplied by the host.
  else if (typeof define === 'function' && define.amd)
    // AMD
    // @ts-expect-error The optional AMD loader is supplied by the host.
    define(['../../codemirror/lib/codemirror'], mod);
  else mod(CodeMirror);
})((instance: typeof CodeMirror) => exports.initAbapMode(instance));
