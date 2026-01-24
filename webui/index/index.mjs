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
      c.lsGetConfig(id).then(u.ignoreIfNull)
        .then(config => config?.name).then(u.ignoreIfNull)
        .then(name => a.textContent = name);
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

const configureOpenList = () => {
  qs('.ctr.open .input button').then(addListener('click', (btn, e) => {
    closest('.input')(btn).then(eqs('input')).then(openListOrError);
  }));
  qs('.ctr.open .input input').then(addListener('keydown', (input, e) => {
    if (e.keyCode === 13) { // Enter
      openListOrError(input);
    }
  }));
  qs('.ctr.open').then(ctr => eqs('.help')(ctr).then(oh =>
    eqs('.formatted-input')(oh).then(fi =>
      eqs('.check-digit-message')(oh).then(cdm =>
        eqs('.input input')(ctr).then(input => {
          const updateFormattedInput = () => {
            fi.textContent = formatListId(input.value);
            const [isValid, reason, vcd] = isValidListId(input.value);
            if (reason === 'verhoeff') {
              cdm.textContent = 'The last digit should be a '+vcd+'.';
            }
            u.setClassEnabled('valid', isValid)(fi);
            u.setClassEnabled('hide', reason !== 'verhoeff')(cdm);
          };
          input.addEventListener('input', e => updateFormattedInput());
          updateFormattedInput();
        })))));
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

  // Taking this out for now. Names should just come from local storage.
  // Visiting the list will set local storage.
  // fetchConfigs().then(u.lsPut('list-configs')).then(setListNames);

  document.documentElement.style.visibility = 'visible';

};

eh.installRootErrorHandler();

window.addEventListener('load', main);
