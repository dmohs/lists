import {Task} from './boxeithertask.mjs';

const rejectBadResponse = r => Task((rej, res) => {
  if (r.ok) { res(r); }
  else {
    r.text().then(body => {
      try {
        r.bodyJson = JSON.parse(body);
      } catch (e) {
        r.bodyText = body;
      }
      rej(r);
    });
  }
});

export const tfetch =
  (url, opts) => Task.fromP(fetch(url, opts)).chain(rejectBadResponse);

