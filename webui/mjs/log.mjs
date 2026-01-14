import {isString, qid, qs, qsOrThrow} from './utils.mjs'

export const log = (msg) => {
  qs('#log').map(el => {
    const s = isString(msg) ? msg : JSON.stringify(msg)
    el.appendChild(new Text(s+'\n'))
    el.scrollTop = el.scrollHeight
  });
  return msg;
}

export const logn = (msg) => {
  log(msg)
}

export const showLog = () => {
  qs('.log-root').map(el => { el.classList.remove('hidden'); });
  qid('show-logs').map(el => { el.classList.add('hidden'); });
  qid('hide-logs').map(el => { el.classList.remove('hidden'); });
  qid('log').map(el => { el.scrollTop = el.scrollHeight; });
}

export const hideLog = () => {
  qs('.log-root').map(el => { el.classList.add('hidden'); });
  qid('hide-logs').map(el => { el.classList.add('hidden'); });
  qid('show-logs').map(el => { el.classList.remove('hidden'); })
}

export const addListeners = () => {
  qid('show-logs').map(el => {
    el.addEventListener('click', e => { showLog(); });
  });
  qid('hide-logs').map(el => {
    el.addEventListener('click', e => { hideLog(); })
  });
}
