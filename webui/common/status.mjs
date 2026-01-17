import {log} from '../common/log.mjs';
import {isString, eqs, qid, qs, qsa} from '../common/utils.mjs';
import * as u from '../common/utils.mjs';

const setStatusRed = () => eqs('#status')().then(el => {
  el.classList.remove('green');
  el.classList.add('red');
  el.classList.remove('orange');
});
const setStatusGreen = () => eqs('#status')().then(el => {
  el.classList.add('green');
  el.classList.remove('red');
  el.classList.remove('orange');
});
const setStatusOrange = () => eqs('#status')().then(el => {
  el.classList.remove('green');
  el.classList.remove('red');
  el.classList.add('orange');
});
const resetStatus = () => eqs('#status')().then(el => {
  el.classList.remove('red');
  el.classList.remove('green');
  el.classList.remove('orange');
});

const statusQueue = [];
let currentStatusTics = Infinity;
let sawRed = false;

export const pushStatusSuccess = msg => {
  if (statusQueue.length > 0) {
    statusQueue.push('space');
  }
  statusQueue.push('green');
  return log(msg);
};

export const pushStatusFailure = msg => {
  if (statusQueue.length > 0) {
    statusQueue.push('space');
  }
  statusQueue.push('red');
  sawRed = true;
  log(msg);
  return Promise.reject(msg);
};

export const clearFailure = () => {
  sawRed = false;
  resetStatus();
};

const setStatusFromQueue = status => {
  if (status === 'red') {
    setStatusRed();
  } else if (status === 'green') {
    if (sawRed) {
      setStatusOrange();
    } else {
      setStatusGreen();
    }
  } else { // space
    resetStatus();
  }
};

const ticStatus = () => {
  // console.log(currentStatusTics, statusQueue);
  if (statusQueue.length > 0) {
    if (currentStatusTics === 0) {
      setStatusFromQueue(statusQueue[0]);
    }
    ++currentStatusTics;
    if (statusQueue.length > 1 && currentStatusTics > 2) {
      statusQueue.shift();
      currentStatusTics = 0;
    } else if (currentStatusTics > 20) {
      statusQueue.shift();
      currentStatusTics = 0;
      if (!sawRed) {
        resetStatus();
      }
    }
  }
};

export const startStatusTics = () => { setInterval(ticStatus, 100); };

export const catchResponse = r => {
  pushStatusFailure(r.status+' from '+r.url);
  return r;
};

export const logResponse = r => {
  pushStatusSuccess(r.status+' from '+r.url);
  return r;
};
