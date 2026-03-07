import {tfetch} from './api.mjs';
import {dqsels3, eqsels3} from './domselection.mjs';
import * as eh from './error-handling.mjs';
import * as ch from './challenge.mjs';
import * as c from './common.mjs';
import {log} from './log.mjs';
import * as l from './log.mjs';
import * as s from './status.mjs';
import {isString, dqsel, dqsels, eqsel, eqsels, qid, qs, qsa, eqs, eqsa, addListener, closest}
from './utils.mjs';
import * as u from './utils.mjs';
import * as verhoeff from './verhoeff.mjs';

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

const qss = (sctr, schildren) => new Promise((res, rej) =>
  qs(sctr).then(ctr => res(ctr, schildren.map(sc => eqs(sc)(ctr)))));

const isEnterKeyCode = e => e.keyCode === 13;
const withEnterKeyCode = f => e => isEnterKeyCode(e) ? f(e) : null;
const isEscKeyCode = e => e.keyCode === 27;
const withEscKeyCode = f => e => isEscKeyCode(e) ? f(e) : null;

const configureOpenList = () => {
  qs('.ctr.open').then(ctr =>
    eqsels(ctr, ['.input input', '.input button', '.help'])
      .map(([input, btn, help]) => {
        btn.addEventListener('click', e => openListOrError(input));
        input.addEventListener('keydown', withEnterKeyCode(e => openListOrError(input)));
        eqsels(help, ['.formatted-input', '.check-digit-message']).map(([fi, cdm]) => {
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

const addSignInListeners = userStatus => {
  dqsels3([
    [userStatus, '.signed-out'],
    ['.dialog.sign-in',
     'input.username', 'input.password',
     'button.cancel', 'button.sign-in', '.ctr.error'
    ]
  ], ([
    [_, signedOut],
    [dialogSignIn,
     inputUsername, inputPassword,
     btnCancel, btnSignIn, ctrError
    ]
  ]) => {
    const maybeToggleSignInButton = () => {
      btnSignIn.disabled = inputUsername.value.trim() === ''
        || inputPassword.value === '';
      ctrError.classList.remove('show');
    };
    const submitIfValid = () => {
      if (btnSignIn.disabled) { return; }
      btnSignIn.disabled = true;
      const username = inputUsername.value.trim();
      const password = inputPassword.value;
      tfetch(`/api/usernames/${username}/sessions`, {
        method: 'POST', credentials: 'include', body: JSON.stringify({password})
      }).fork(
        r => {
          btnSignIn.disabled = false;
          ctrError.textContent = r.bodyText;
          ctrError.classList.add('show');
        },
        r => {
          btnSignIn.disabled = false;
          document.body.classList.remove('signing-in');
          userStatus.classList.add('signed-in');
        });
    };

    signedOut.addEventListener('click', e => {
      document.body.classList.add('signing-in');
      maybeToggleSignInButton();
      inputUsername.focus();
    });

    btnCancel.addEventListener('click', e =>
      document.body.classList.remove('signing-in'));
    btnSignIn.addEventListener('click', e => submitIfValid());
    inputUsername.addEventListener('input', e => maybeToggleSignInButton());
    inputPassword.addEventListener('input', e => maybeToggleSignInButton());
    inputUsername.addEventListener('keyup', withEnterKeyCode(e => submitIfValid()));
    inputPassword.addEventListener('keyup', withEnterKeyCode(e => submitIfValid()));
  });
};

const addSignOutListeners = userStatus => {
  dqsels3([
    [userStatus, '.signed-in'],
    ['.dialog.sign-out', 'button.save-lists', 'button.close', 'button.sign-out']
  ], ([
    [_, signedIn],
    [dialogSignOut, btnSaveLists, btnClose, btnSignOut]
  ]) => {
    signedIn.addEventListener('click', e => {
      document.body.classList.add('signing-out');
    });

    btnSaveLists.addEventListener('click', e => {
      c.lsGetListIds().then(ids =>
        tfetch('/api/session/lists', {
          method: 'POST',
          credentials: 'include',
          body: JSON.stringify(ids)
        }).chainFromP(r => r.json())
          .map(c.lsPutListIds())
          .fquiet());
    });
    btnClose.addEventListener('click', e => {
      document.body.classList.remove('signing-out');
    });
    btnSignOut.addEventListener('click', e => {
      tfetch('/api/session', {
        method: 'DELETE',
        credentials: 'include'
      }).fork(
        console.error,
        r => {
          document.body.classList.remove('signing-out');
          userStatus.classList.remove('signed-in');
        }
      );
    });
  });
};

const addSignInOutListeners = userStatus => {
  addSignInListeners(userStatus);
  addSignOutListeners(userStatus);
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

  dqsels3(['#title-bar .ctr.user-status'], ([us]) => {
    tfetch('/api/session').fork(
      r => null, // No session.
      r => us.classList.add('signed-in')
    );
    addSignInOutListeners(us);
  });
  window.addEventListener('keydown', withEscKeyCode(e => {
    document.body.classList.remove('signing-in');
    document.body.classList.remove('signing-out');
  }));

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
