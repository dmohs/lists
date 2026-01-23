import {log} from '../common/log.mjs';
import {isString, eqs, qid, qs, qsa} from '../common/utils.mjs';
import * as u from '../common/utils.mjs';

const statusTicIntervalMs = 40;

const resetStatus = () => qs('#status').then(el => {
  el.classList.remove('white');
  el.classList.remove('red');
  el.classList.remove('green');
  el.classList.remove('orange');
  return el;
});
const setStatusWhite = () => qs('#status').then(resetStatus).then(el => {
  el.classList.add('white');
});
const setStatusRed = () => qs('#status').then(resetStatus).then(el => {
  el.classList.add('red');
  return el;
});
const setStatusGreen = () => qs('#status').then(resetStatus).then(el => {
  el.classList.add('green');
  return el;
});
const setStatusOrange = () => qs('#status').then(resetStatus).then(el => {
  el.classList.add('orange');
  return el;
});

const statusQueue = [];
let currentStatusTics = 0;
let sawRed = false;

export const pushStatusPending = msg => {
  if (statusQueue.length > 0) {
    statusQueue.push('space');
  }
  statusQueue.push('white');
  return log(msg);
};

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
  if (status === 'white') {
    setStatusWhite();
  } else if (status === 'red') {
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
    } else if (currentStatusTics > 10) {
      statusQueue.shift();
      currentStatusTics = 0;
      if (!sawRed) {
        resetStatus();
      }
    }
  }
};

export const startStatusTics = () => { setInterval(ticStatus, statusTicIntervalMs); };

export const catchResponse = r => {
  pushStatusFailure(r.status+' from '+r.url);
  return r;
};

export const logResponse = r => {
  pushStatusSuccess(r.status+' from '+r.url);
  return r;
};
