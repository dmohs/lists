import * as eh from '../common/error-handling.mjs';
import * as ch from '../common/challenge.mjs';
import * as c from '../common/common.mjs';
import {log} from '../common/log.mjs';
import * as l from '../common/log.mjs';
import * as s from '../common/status.mjs';
import {isString, qid, qs, qsa, eqs, eqsa, addListener, closest}
from '../common/utils.mjs';
import * as u from '../common/utils.mjs';
import * as verhoeff from '../common/verhoeff.mjs';

const loadLists = () => {
  qs('#lists-container ul').then(ctr => {
    c.lsGetListIds().then(ids => ids.map(id => {
      const el = document.getElementById('list-link-template').content.cloneNode(true);
      el.querySelector('li').id ='item-list-'+id;
      const a = el.querySelector('a');
      a.href = '/lists/'+id;
      a.textContent = id;
      c.lsGetConfig(id).then(u.rejectIfNull)
        .then(config => config?.name).then(u.rejectIfNull)
        .then(name => a.textContent = name)
        .catch(u.catchNullOrReject);
      ctr.appendChild(el);
    }));
  });
};

/* See comment at call site.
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
      c.lsGetListIds()
      .then(ids => Promise.allSettled(ids.map(id => fetchListConfig(id)))
            .then(results => results.map(r => r.value))
            .then(configs =>
              ids.reduce((acc, id, i) => ({...acc, [id]: configs[i]}), {})));

const setListNames = configsById =>
      c.lsGetListIds()
      .then(ids => ids.map(id => {
        const n = configsById[id]?.name;
        if (n) {
          qid('item-list-'+id).then(el => { el.querySelector('a').textContent = n; });
        }
      }));
*/

const digitsOnly = s => s.replace(/\D/g, '');

const isValidListId = candidate => {
  const digits = digitsOnly(candidate.trim());
  if (digits.length < 20) { return [false, 'short']; }
  if (digits.length > 20) { return [false, 'long']; }
  if (!verhoeff.verhoeffValidate(digits)) {
    const checkDigit = verhoeff.verhoeffDigit(digits.slice(0, -1));
    return [false, 'verhoeff', checkDigit];
  }
  return [true];
};

const formatListId = str =>
      digitsOnly(str.trim()).split('').partition(4).map(x => x.join('')).join('-');

const openListOrError = input => {
  const [isValid, reason, vcd] = isValidListId(input.value);
  if (!isValid) {
    return;
  }
  const formatted = formatListId(input.value);
  window.location.href = '/lists/'+formatted;
};

const eqsels = csels => ctr => Promise.all(csels.map(sel => eqs(sel)(ctr)));

const qss = (sctr, schildren) => new Promise((res, rej) =>
  qs(sctr).then(ctr => res(ctr, schildren.map(sc => eqs(sc)(ctr)))));

const isEnterKeydown = e => e.keyCode === 13;
const withEnterKeydown = f => e => isEnterKeydown(e) ? f(e) : null;

const configureOpenList = () => {
  qs('.ctr.open').then(ctr =>
    eqsels(['.input input', '.input button', '.help'])(ctr)
      .then(([input, btn, help]) => {
        btn.addEventListener('click', e => openListOrError(input));
        input.addEventListener('keydown', withEnterKeydown(e => openListOrError(input)));
        eqsels(['.formatted-input', '.check-digit-message'])(help)
          .then(([fi, cdm]) => {
            const updateFormattedInput = () => {
              fi.textContent = formatListId(input.value);
              const [isValid, reason, vcd] = isValidListId(input.value);
              if (reason === 'verhoeff') {
                cdm.textContent = 'The last digit should be a '+vcd+'.';
              }
              u.setClassEnabled('valid', isValid)(fi);
              u.setClassEnabled('hide', reason !== 'verhoeff')(cdm);
              btn.disabled = !isValid;
            };
            input.addEventListener('input', e => updateFormattedInput());
            updateFormattedInput();
          });
      }));
};

const addCreateListener = () => {
  qs('button.create').then(el => { el.addEventListener('click', e => {
    fetch('/api/random-list-id')
      .then(u.rejectBadResponse).catch(u.catchAndReject(s.catchResponse))
      .then(r => r.text()).then(t => t.trim())
      .then(listId => {
        c.lsGetListIds()
          .then(ids => ids.includes(listId) ? Promise.reject(listId) : ids)
          .then(ids => [...ids, listId])
          .then(c.lsPutListIds())
          .catch(existingListId => null);
        return listId;
      })
      .then(listId => { window.location.href = '/lists/'+listId; });
  });});
};

const configureAdvancedPanel = () => {
  eqs('button.advanced.show')().then(btn => btn.addEventListener('click', e => {
    eqs('.panel.advanced')().then(pnl => {
      pnl.classList.remove('hidden');
      const st = document.documentElement.scrollTop;
      pnl.scrollIntoView({block: 'nearest'});
      requestAnimationFrame(() => { // runs after scroll
        if (document.documentElement.scrollTop > st) {
          document.documentElement.scrollTop += 4;
        }
      });
    });
    btn.disabled = true;
  }));
  eqs('.panel.advanced button.close')().then(btn => btn.addEventListener('click', e => {
    eqs('button.advanced.show')().then(btn => btn.disabled = false);
    closest('.panel.advanced')(btn).then(pnl => pnl.classList.add('hidden'));
  }));
  eqs('.panel.advanced button.clearls')().then(btn => btn.addEventListener('click', e => {
    c.lsGetListIds().then(ids => {
      log('Clearing local storage...');
      log(ids);
      localStorage.clear();
      log('Cleared.');
      c.lsPutListIds()(ids).then(_ => {
        log(ids.length+' list IDs written.');
      });
    });
  }));
};

const rememberNavs = () => {
  qs('#lists-container').then(u.addListener('click', (ctr, e) => {
    if (e.target.matches('a')) {
      sessionStorage.setItem('navFromIndex', 't');
    }
  }));
};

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
  configureOpenList();
  addCreateListener();
  configureAdvancedPanel();
  rememberNavs();

  // Taking this out for now. Names should just come from local storage.
  // Visiting the list will set local storage.
  // fetchConfigs().then(u.lsPut('list-configs')).then(setListNames);

  document.documentElement.style.visibility = 'visible';
};

const handlePageshow = () => {
  sessionStorage.removeItem('navFromIndex');
};

eh.installRootErrorHandler();
window.addEventListener('load', main);
window.addEventListener('pageshow', handlePageshow);
