import * as eh from '../common/error-handling.mjs';
import * as ch from '../common/challenge.mjs';
import {log} from '../common/log.mjs';
import * as l from '../common/log.mjs';
import * as s from '../common/status.mjs';
import {isString, eqs, qid, qs, qsa} from '../common/utils.mjs';
import * as u from '../common/utils.mjs';

const loadLists = () => {
  qs('#lists-container ul').map(c => {
    u.lsGetOr({})('list-configs').then(configsById => {
      u.lsGetOr([])('list-ids').then(ids => ids.map(id => {
        const el = document.getElementById('list-link-template').content.cloneNode(true);
        el.querySelector('li').id ='item-list-'+id;
        const a = el.querySelector('a');
        a.href = '/lists/'+id;
        a.textContent = configsById[id]?.name ?? id;
        c.appendChild(el);
      }));
    });
  });
};

const fetchListConfig = listId =>
      fetch('/api/lists/'+listId+'/challenge')
      .then(u.rejectBadResponse).catch(u.catchAndReject(s.catchResponse))
      .then(s.logResponse)
      .then(r => r.json())
      .then(ch.solve)
      .then(solution => ({pow: solution}))
      .then(headers => fetch('/api/lists/'+listId+'/config', {headers}))
      .then(u.rejectBadResponse).catch(u.catchAndReject(s.catchResponse))
      .then(s.logResponse)
      .then(r => r.json());

const fetchConfigs = () =>
      u.lsGetOr([])('list-ids')
      .then(ids => Promise.allSettled(ids.map(id => fetchListConfig(id)))
            .then(results => results.map(r => r.value))
            .then(configs =>
              ids.reduce((acc, id, i) => ({...acc, [id]: configs[i]}), {})));

const setListNames = configsById =>
      u.lsGetOr([])('list-ids')
      .then(ids => ids.map(id => {
        const n = configsById[id]?.name;
        if (n) {
          qid('item-list-'+id).map(el => { el.querySelector('a').textContent = n; });
        }
      }));

const main = () => {
  l.addListeners(() => {
    s.clearFailure();
    log('Log cleared.');
  });
  log({
    coarsePointer: u.isPointerCoarse(),
    finePointer: u.isPointerFine(),
    canHover: u.canHover(),
    cannotHover: u.cannotHover()
  });
  s.startStatusTics();
  loadLists();
  fetchConfigs().then(u.lsPut('list-names')).then(setListNames);
  document.documentElement.style.visibility = 'visible';

  qid('create').map(el => { el.addEventListener('click', e => {
    fetch('/api/random-list-id').then(u.rejectBadResponse)
    .then(r => r.text()).then(t => t.trim())
    .then(listId => {
      u.lsGetOr([])('list-ids')
        .then(ids => ids.includes(listId) ? Promise.reject(listId) : ids)
        .then(ids => [...ids, listId])
        .then(u.lsPut('list-ids'))
        .catch();
      return listId;
    })
    .then(listId => { window.location.href = '/lists/'+listId; });
  });});
};

eh.installRootErrorHandler();

window.addEventListener('load', main);
