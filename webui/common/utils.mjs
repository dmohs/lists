export const isString = s => {
  return (typeof s === 'string' || s instanceof String);
};

export const delay = ms =>
  new Promise((res, rej) => ms > 0 ? setTimeout(res, ms) : res());

export const rejectBadResponse = r => new Promise((res, rej) => {
  if (r.ok) { res(r); } else { rej(r); }
});

export const ignoreIfNull = x => new Promise((res, rej) => { if (x) { res(x); }});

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

export const qs = s => {
  const el = document.querySelector(s);
  if (el === null) { throw new Error('No element found for selector \''+s+'\''); }
  return [el];
};

export const eqs = s => parent_ => new Promise((res, rej) => {
  const parent = parent_ ?? document;
  const el = parent.querySelector(s);
  if (el) { res(el); }
  else { rej(new Error(`No element found for selector '${s}'`)); }
});

export const eqsa = s => parent_ => new Promise((res, rej) => {
  const parent = parent_ ?? document;
  const els = parent.querySelectorAll(s);
  res([...els]);
});

export const closest = s => el => new Promise((res, rej) => {
  const result = el.closest(s);
  if (result) { res(result); }
  else { rej(new Error(`No closest element for selector '${s}'`)); }
});

export const setClassEnabled = (className, enabled) => el => {
  if (enabled) { el.classList.add(className); }
  else { el.classList.remove(className); }
};

export const qsOrThrow = qs;

export const qsOrIgnore = s => {
  const el = document.querySelector(s);
  if (el === null) { return [] }
  return [el];
}

export const qsa = s => [...document.querySelectorAll(s)];

export const qid = id => {
  const el = document.getElementById(id);
  if (el === null) { throw new Error('No element found with ID \''+id+'\'') }
  return [el];
}

// Detect coarse (finger) vs fine (mouse) pointer
export const isPointerCoarse = () => window.matchMedia('(pointer: coarse)').matches;
export const isPointerFine = () => window.matchMedia('(pointer: fine)').matches;

// Detect hover capability
export const canHover = () => window.matchMedia('(hover: hover)').matches;
export const cannotHover = () => window.matchMedia('(hover: none)').matches;

export const withFixedScroll = (sel, f) => {
  const el = document.querySelector(sel);
  const y = el.getBoundingClientRect().top;

  f();

  requestAnimationFrame(() => {
    const newY = el.getBoundingClientRect().top;
    window.scrollBy(0, newY - y);
  });
};
