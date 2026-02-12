import {Box, Either, Task} from './boxeithertask.mjs';

export const isString = s => {
  return (typeof s === 'string' || s instanceof String);
};

Array.prototype.rev = function() { const xs = [...this].reverse(); return xs; };
Array.prototype.interpose = function(sep) {
  if (this.length === 0) { return this; }
  return this.reduce((acc, x) => [...acc, sep, x], []).slice(1);
};
Array.prototype.partition = function(n) {
  return this.reduce(
    (acc, x, i) => i % n === 0 ? [[x], ...acc] : [[...acc[0], x], ...acc.slice(1)],
    []
  ).rev();
};
export const cmp = (a, b) => a < b ? -1 : a === b ? 0 : 1;
Array.prototype.sort_ = function(f) {
  const x = [...this];
  x.sort(f);
  return x;
};

export const delay = ms =>
    new Promise((res, rej) => ms === null ? res() : setTimeout(res, ms));

export const rejectBadResponse = r => new Promise((res, rej) => {
  if (r.ok) { res(r); }
  else {
    r.text().then(body => {
      r.bodyText = body;
      rej(r);
    });
  }
});

export const rejectIfNull = x => new Promise((res, rej) => {
  if (x === null || x === undefined) { rej(x); } else { res(x); }
});

// Ignore a null by resolving it. Anything else should be an unhandled rejection.
export const catchNullOrReject = x => new Promise((res, rej) => {
  if (x === null || x === undefined) { res(x); } else { rej(x); }
});

export const catchAndReject = f => promisedValue => Promise.reject(f(promisedValue));

export const lsGet = k => new Promise((res, rej) => {
  const v = localStorage.getItem(k);
  if (v) { res(JSON.parse(v)); } else { rej(new Error('No value for key "'+k+'"')); }
});

export const lsGetOr = ifNull => k => lsGet(k).catch(e => ifNull);

export const lsPut = k => v => new Promise((res, rej) => {
  localStorage.setItem(k, JSON.stringify(v));
  res(v);
});

//
// ** DOM Utils
//

export const dqsels = sels => Box.of(sels.map(sel => document.querySelector(sel)));
export const dqsel = sel => dqsels([sel]).map(([el]) => el);
export const eqsels =
  (parent, sels) => Box.of(sels.map(sel => parent.querySelector(sel)));
export const eqsel = (parent, sel) => eqsels(parent, [sel]).map(([el]) => el);
export const dqselall = sel => [...document.querySelectorAll(sel)];

export const eqs = s => parent_ => new Promise((res, rej) => {
  const parent = parent_ ?? document;
  const el = parent.querySelector(s);
  if (el) { res(el); }
  else { rej(new Error(`No element found for selector '${s}'`)); }
});

export const qs = s => eqs(s)();

export const eqsa = s => parent_ => {
  const parent = parent_ ?? document;
  return [...parent.querySelectorAll(s)];
};

export const qsa = s => eqsa(s)(document);

export const closest = s => el => new Promise((res, rej) => {
  const result = el.closest(s);
  if (result) { res(result); }
  else { rej(new Error(`No closest element for selector '${s}'`)); }
});

export const qid = id => new Promise((res, rej) => {
  const el = document.getElementById(id);
  if (el === null) { rej(new Error('No element found with ID \''+id+'\'')); }
  res(el);
});

export const addClass = className => el => { el.classList.add(className); return el; };
export const remClass = className => el => { el.classList.remove(className); return el; };

export const setClassEnabled = (className, enabled) => el => {
  if (enabled) { el.classList.add(className); }
  else { el.classList.remove(className); }
};

export const addListener = (eventName, cb) => el =>
    el.addEventListener(eventName, e => cb(el, e));

// Detect coarse (finger) vs fine (mouse) pointer
export const isPointerCoarse = () => window.matchMedia('(pointer: coarse)').matches;
export const isPointerFine = () => window.matchMedia('(pointer: fine)').matches;

// Detect hover capability
export const canHover = () => window.matchMedia('(hover: hover)').matches;
export const cannotHover = () => window.matchMedia('(hover: none)').matches;

export const withFixedScroll = (elOrSel, f) => {
  const el = isString(elOrSel) ? document.querySelector(elOrSel) : elOrSel;
  const y = el.getBoundingClientRect().top;

  f();

  requestAnimationFrame(() => {
    const newY = el.getBoundingClientRect().top;
    window.scrollBy(0, newY - y);
    // console.log(elOrSel, 'scrolled', newY, y, newY - y);
  });
};
