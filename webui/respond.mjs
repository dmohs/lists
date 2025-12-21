await crypto.subtle.digest('SHA-256', e.encode(s)).then(b => [...new Uint8Array(b)].map(x => x.toString(16).padStart(2, '0')).join(''))
