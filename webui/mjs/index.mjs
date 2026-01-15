import * as eh from './error-handling.mjs';
import * as ch from './challenge.mjs';
import {log} from './log.mjs';
import * as l from './log.mjs';
import {isString, qid, qs, qsa} from './utils.mjs';
import * as u from './utils.mjs';

const main = () => {
  l.addListeners();
  log({
    coarsePointer: u.isPointerCoarse(),
    finePointer: u.isPointerFine(),
    canHover: u.canHover(),
    cannotHover: u.cannotHover()
  });
  document.documentElement.style.visibility = 'visible';

  qid('create').map(el => { el.addEventListener('click', e => {
    fetch('/api/random-list-id').then(u.rejectBadResponse)
    .then(r => r.text()).then(t => t.trim())
    .then(listId => {
      u.lsGetOr([])('list-ids')
        .then(ids => [...ids, listId])
        .then(u.lsPut('list-ids'));
      return listId;
    })
    .then(listId => { window.location.href = '/lists/'+listId; });
  });});
};

eh.installRootErrorHandler();

window.addEventListener('load', main);
