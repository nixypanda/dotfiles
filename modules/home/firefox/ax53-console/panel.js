(() => {
  if (window !== top || !['http://192.168.0.1','https://192.168.0.1'].includes(location.origin)
      || document.querySelector('meta[name="version"]')?.content !== 'AX53v1_1.11.0_2026-01-05T02:52:45.222Z'
      || document.querySelector('#ax53-local-profiles')) return;
  const host = document.createElement('aside');
  host.id = 'ax53-local-profiles';
  document.body.append(host);
  const root = host.attachShadow({mode:'open'});
  const el = (tag,text) => Object.assign(document.createElement(tag),{textContent:text});
  const style = el('style',`:host{position:fixed;bottom:1rem;right:1rem;z-index:9999;font:14px system-ui;color:#173337}
  section,button{background:white;color:#173337;border:1px solid #55858a;border-radius:6px;padding:.5rem}
  section{max-width:min(90vw,28rem);max-height:60vh;overflow:auto;margin-bottom:.4rem;box-shadow:0 2px 12px #0003} button{cursor:pointer}
  h2,h3,p{margin:.5rem 0} article{padding:.5rem;border-top:1px solid #bdcecf}
  ul{padding:0;list-style:none} li{display:flex;align-items:center;justify-content:space-between;gap:.75rem;border-bottom:1px solid #eee;padding:.25rem}
  select{max-width:100%;display:block;margin:.5rem 0} summary{cursor:pointer;margin:.5rem 0} button:disabled{opacity:.6}`);
  const panel = el('section',''), toggle = el('button','Local profile controls');
  panel.hidden = true;
  root.append(style,panel,toggle);
  let busy = false;
  const opts = {preventError:true,preventSuccess:true};
  async function call(operation, fields={}) {
    const {s:client} = await import('/webpages/js/update-store-DQkZxaRI.js');
    // The client's v2 mode preserves arrays (including empty and singleton lists).
    const prefix = operation === 'setDevicesList' ? '/v2' : '';
    const result = await client.requestFull(`${prefix}/admin/avira_parental_control?form=avira_pactrl`,{operation,...fields},opts);
    if (result?.success !== true) throw Error('Router did not confirm the operation.');
    return result.data;
  }
  async function profiles() {
    const data = await call('getOwnerTotalData');
    if (!Array.isArray(data?.ownerList)) throw Error('Unexpected profile response.');
    return data.ownerList;
  }
  function eligible(p) {
    return p?.ownerId != null && Array.isArray(p.clientList) &&
      p.clientList.every(d => typeof d.mac === 'string') && typeof p.internetBlocked === 'boolean';
  }
  const membership = p => JSON.stringify(p.clientList.map(d=>d.mac).sort());
  const complete = p => eligible(p) && Number(p.allDeviceCount) === p.clientList.length &&
    new Set(p.clientList.map(d=>d.mac)).size === p.clientList.length;
  let devices = [];
  async function candidates() {
    const data = await call('getDevicesList');
    if (!Array.isArray(data?.clientList)) throw Error('Device list unavailable.');
    return data.clientList.filter(d=>String(d.ownerId)==='-1' && typeof d.mac==='string');
  }
  async function refresh(note='') {
    const list = await profiles();
    try { devices = await candidates(); }
    catch { devices=[]; note += ' Available-device list unavailable.'; }
    draw(list,note);
  }
  async function edit(p,d,add) {
    if (busy || !confirm(`${add?'Add':'Remove'} ${d.name || d.mac} (${d.mac}) ${add?'to':'from'} ${p.name}?${add && p.internetBlocked?' This profile is paused.':''}`)) return;
    busy=true;
    try {
      const before=await profiles(), fresh=before.find(x=>x.ownerId===p.ownerId);
      if (!complete(fresh) || membership(fresh)!==membership(p) || fresh.internetBlocked!==p.internetBlocked)
        throw Error('Profile changed. Review the refreshed list.');
      if (add && (!(await candidates()).some(x=>x.mac===d.mac) || before.some(x=>x.clientList?.some(v=>v.mac===d.mac))))
        throw Error('Device is already assigned or no longer available.');
      const macs=fresh.clientList.map(v=>v.mac);
      const next=add?[...macs,d.mac]:macs.filter(mac=>mac!==d.mac);
      await call('setDevicesList',{ownerId:p.ownerId,allDeviceMac:next});
      const after=(await profiles()).find(x=>x.ownerId===p.ownerId);
      if (!complete(after) || membership(after)!==JSON.stringify(next.slice().sort()))
        throw Error('Membership not confirmed.');
      await refresh(`${d.name || d.mac} ${add?'added to':'removed from'} ${p.name}.`);
    } catch(e) {
      try { await refresh(`${e?.message || 'Membership update not confirmed.'} No retry sent.`); }
      catch { panel.replaceChildren(el('p','State unknown. Reopen the panel to refresh.')); }
    } finally { busy=false; }
  }
  function draw(list,note='') {
    panel.replaceChildren(el('h2','Local profiles'));
    if (note) panel.append(el('p',note));
    if (!list.length) panel.append(el('p','No profiles configured.'));
    for (const p of list) {
      const card=el('article',''); panel.append(card);
      card.append(el('h3',String(p.name || 'Unnamed profile')),el('p',
        p.internetBlocked === true ? 'Internet paused' : p.internetBlocked === false ? 'Internet allowed' : 'Pause state unknown'));
      const ul = el('ul','');
      for (const d of p.clientList || []) {
        const row=el('li',`${d.name || 'Device'} — ${d.mac || 'MAC unknown'}`);
        if(complete(p)){const rm=el('button','Remove');rm.onclick=()=>edit(p,d,false);row.append(rm);}
        ul.append(row);
      }
      if (eligible(p)) {
        const target = !p.internetBlocked;
        const btn = el('button',target ? 'Pause internet' : 'Resume internet');
        btn.onclick = async () => {
          if (busy || !confirm(`${btn.textContent} for all ${p.clientList.length} devices in ${p.name}?`)) return;
          busy = true; btn.disabled = true;
          try {
            const fresh = (await profiles()).find(x=>x.ownerId === p.ownerId);
            if (!eligible(fresh) || membership(fresh) !== membership(p) || fresh.internetBlocked !== p.internetBlocked)
              throw Error('Profile changed.');
            await call('internetBlock',{ownerId:p.ownerId,internetBlocked:target});
            const after = await profiles();
            draw(after,after.find(x=>x.ownerId === p.ownerId)?.internetBlocked === target
              ? 'Router confirmed profile state. Check connectivity from the device.'
              : 'Requested state not confirmed.');
          } catch {
            try { draw(await profiles(),'Action not confirmed. Current state re-read; no retry sent.'); }
            catch { panel.replaceChildren(el('p','State unknown. Sign in and reopen the panel before retrying.')); }
          } finally { busy = false; }
        };
        card.append(btn);
      }
      const members=el('details','');members.append(el('summary',`Manage devices (${p.clientList?.length ?? 0})`),ul);card.append(members);
      if(complete(p)){
        const pick=el('select','');pick.setAttribute('aria-label',`Add device to ${p.name}`);
        const initial=el('option',devices.length?'Choose an unassigned device':'No unassigned devices');initial.value='';pick.append(initial);
        const add=el('button','Add to profile');add.disabled=true;
        for(const d of devices){const o=el('option',`${d.name || 'Device'} — ${d.mac}`);o.value=d.mac;pick.append(o);}
        pick.onchange=()=>{add.disabled=!pick.value;};
        add.onclick=()=>{const d=devices.find(x=>x.mac===pick.value);if(d)edit(p,d,true);};
        members.append(pick,add);
      }
    }
  }
  toggle.onclick = async () => {
    if (busy) return;
    panel.hidden = !panel.hidden;
    if (panel.hidden) return;
    busy = true;
    panel.replaceChildren(el('p','Reading profiles…'));
    try { await refresh(); }
    catch { panel.replaceChildren(el('p','Could not read profiles. Sign in locally, then reopen this panel.')); }
    finally { busy = false; }
  };
})();
