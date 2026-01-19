import {log} from './log.mjs';
import {isString, qid, qs, qsa, eqs, eqsa, closest} from '../common/utils.mjs';
import * as u from './utils.mjs';

const maxAttemptCount = 1_000;

export const solve = async ({challenge, difficulty}) => {
  log('solving: '+challenge+', difficulty: '+difficulty
      +', max attempts: '+maxAttemptCount);
  const encoder = new TextEncoder();
  const crypto = window.crypto.subtle;
  const attempt = suffix => new Promise((res, rej) =>
    crypto.digest('SHA-256', encoder.encode(challenge+suffix))
      .then(hash => new Uint8Array(hash).toHex())
      .then(solution => {
        // log('attempt '+suffix+': '+solution);
        if (solution.startsWith('0'.repeat(difficulty))) {
          log('solveChallenge: solved after '+suffix+' attempts.');
          res(suffix);
        } else {
          res(null);
        }
      }));
  for (let i = 1; i <= maxAttemptCount; ++i) {
    const solution = await attempt(i);
    if (solution) { return solution; }
  }
  throw new Error('No solution found after '+maxAttemptCount+' attempts');
};
