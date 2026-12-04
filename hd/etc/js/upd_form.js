/**
 * upd_form.js — rows added, moved and removed in place in the update forms
 * (updind.txt, updfam.txt), without a round trip to the server.
 *
 * A row kind (witness, event, title...) has lists [data-<list>] of rows
 * [data-<kind>] (their number) and the buttons [data-<kind>-add],
 * [data-<kind>-up] and [data-<kind>-del] of the row_* macros
 * (upd_utils.txt). An add button inserts after its row, else at the head of
 * the list holding it, else of the list of its event or section.
 * A new row is cloned from <template id="tpl_<kind>">, its fields renamed
 * after its number. On submit, the rows are renumbered in page order, from
 * the base the server reads them from up to the first missing number.
 * The sections (card_header) collapse to a one-line summary, remembered per
 * form in the browser. A sex letter typed in a number field [data-sex-occ]
 * (sex_occ macro) sets the sex of its person.
 */
;(function () {
  'use strict';

  // Events whose witnesses may be godparents.
  const GODP = ['#bapt', '#ondo', '#cbap'];

  // Number of the rows in the templates, but those of witnesses.
  const TOKEN = /(?<!\d)99999(?!\d)/g;
  const byToken = (v, list, n) => v.replace(TOKEN, n);

  const KINDS = {
    // Witnesses of event <list number>: fields e0_witn0* in the template;
    // the source line adds at their head, the first one hides its own add.
    witness: {
      list: 'witnesses',
      head: true,
      listKey: list => list.dataset.witnesses,
      rename: (v, list, n) =>
        v.replace(/e0_witn0(?!\d)/g, `e${list.dataset.witnesses}_witn${n}`),
      added(list, row) {
        const e = list.dataset.witnesses;
        const evt = list.dataset.evt;
        if (GODP.includes(evt)) {
          row.querySelector('option[value="godp"]').classList.remove('d-none');
        } else if (evt === '#deat' && !document.getElementById('e_name' + e)?.value) {
          window.set_death_focus?.(e);
        } else if (evt === 'buri_or_crem') {
          window.set_buri?.(e);
        }
      }
    },
    // Events, numbered in the whole form, the fixed ones of updind included.
    event: {
      list: 'events',
      field: /^(e_name|e_date|e_place|e_note|e_src)(\d+)(?!\d)/,
      all: true,
      number: list => next(list.closest('form').querySelectorAll('[data-event]'), 'event'),
      focus: row => row.querySelector('select'),
      added(list, row) {
        window.sortSelectOptions?.(row);
        row.querySelector('option[data-insert]').selected = true;
      }
    },
    title: {
      list: 'titles',
      field: /^(t_ident|t_place|t_name|t_nth|t_main_title|t_date_start|t_date_end)(\d+)(?!\d)/
    },
    relation: {
      list: 'relations',
      field: /^(r)(\d+)(?=_)/
    },
    // Strings of the lists qualifier, alias..., numbered from 0.
    item: {
      list: 'items',
      field: /^(qualifier|alias|first_name_alias|surname_alias)(\d+)$/,
      key: m => m[1],
      listKey: list => list.dataset.items,
      base: 0,
      tpl: list => list.dataset.items
    },
    // Children, added at the end of their list.
    child: {
      list: 'children',
      tail: true,
      field: /^(ch)(\d+)(?!\d)/
    }
  };
  const ACTIONS = ['add', 'up', 'down', 'del'];
  const WITNESS_FIELD = /^e(\d+)_witn(\d+)(?!\d)/;

  const rows = (list, kind) => list.querySelectorAll(`:scope > [data-${kind}]`);
  const next = (els, kind) =>
    1 + Math.max(0, ...Array.from(els, el => +el.getAttribute('data-' + kind)));
  const listOf = (k, btn) => btn.closest(`[data-${k.list}]`)
    || btn.closest('[data-event], .card').querySelector(`[data-${k.list}]`);

  /** Numbers the rows of a list, in their labels, the floating placeholders
   * repeating them and, from 2, the header of their section. */
  function relabel(list, kind) {
    const all = rows(list, kind);
    all.forEach((row, i) => {
      const num = row.querySelector(`[data-${kind}-num]`);
      if (num) {
        num.textContent = i + 1;
        const label = num.closest('label');
        if (label?.control?.classList.contains('placeholder-label')) {
          label.control.parentElement.querySelector('.floating-placeholder')
            ?.replaceChildren(label.textContent.trim());
        }
      }
      const up = row.querySelector(`[data-${kind}-up]`);
      if (up) up.hidden = i === 0;
      const down = row.querySelector(`[data-${kind}-down]`);
      if (down) down.hidden = i === all.length - 1;
      const ins = KINDS[kind].head && row.querySelector(`[data-${kind}-add]`);
      if (ins) ins.hidden = i === 0;
    });
    const count = list.closest('.card')
      ?.querySelector(`:scope > .card-header:has([data-${kind}-add]) [data-section-count]`);
    if (count) count.textContent = all.length > 1 ? ` (${all.length})` : '';
  }

  /** Field behaviours bound at page load, for a row added later. */
  function bind(row) {
    window.initSelectToggle?.(row);
    window.PersonPicker?.bindGroups(row);
    row.querySelectorAll('input[list]').forEach(input =>
      window.GenewebAutocomplete?.enhance(input));
    window.autosize?.(row.querySelectorAll('textarea'));
    window.setupFloatingPlaceholders?.(row);
    row.querySelectorAll('[data-bs-toggle="tooltip"]').forEach(el =>
      window.bootstrap?.Tooltip.getOrCreateInstance(el, { container: 'body', trigger: 'hover' }));
  }

  function add(kind, btn, focus = true) {
    const k = KINDS[kind];
    const list = listOf(k, btn);
    const n = k.number ? k.number(list) : next(rows(list, kind), kind);
    const rename = k.rename || byToken;
    const row = document.getElementById('tpl_' + (k.tpl ? k.tpl(list) : kind))
      .content.firstElementChild.cloneNode(true);
    [row, ...row.querySelectorAll('*')].forEach(el => {
      for (const a of el.attributes) {
        const v = rename(a.value, list, n);
        if (v !== a.value) a.value = v;
      }
    });
    row.setAttribute('data-' + kind, n);
    const toggle = list.closest('.card')?.querySelector(':scope > .card-header [data-section]');
    if (toggle?.getAttribute('aria-expanded') === 'false') setSection(toggle, false);
    const at = btn.closest(`[data-${kind}]`);
    if (at) at.after(row);
    else if (list.contains(btn)) btn.parentElement.after(row);
    else if (k.tail) list.append(row);
    else list.prepend(row);
    relabel(list, kind);
    k.added?.(list, row);
    bind(row);
    if (focus) (k.focus ? k.focus(row) : row.querySelector('input[type="text"]'))?.focus();
    return row;
  }

  /** Adds a godmother and a godfather at the head of a baptism's witnesses,
   * their witness kind locked to godp and their role under their number. */
  function godparents(btn) {
    ['F', 'M'].forEach(sex => {
      const row = add('witness', btn);
      row.querySelectorAll('select[name$="_kind"] option:not([value="godp"])')
        .forEach(option => option.remove());
      row.querySelector('.sex-occ select').value = sex;
      row.querySelector('[data-witness-role]').textContent =
        btn.dataset[sex === 'F' ? 'godmother' : 'godfather'];
    });
  }

  /** Gives the witness list of an event row the event chosen by its type
   * selector, showing the godparents button and the godp kind on the events
   * whose witnesses may be godparents. */
  function setEvt(select) {
    const row = select.closest('[data-event]');
    const list = row?.querySelector('[data-witnesses]');
    if (!list) return;
    const godp = GODP.includes(select.value);
    list.dataset.evt = select.value;
    row.querySelector('[data-witness-godp]').hidden = !godp;
    list.querySelectorAll('option[value="godp"]').forEach(option =>
      option.classList.toggle('d-none', !godp));
  }

  const COLLAPSED = 'upd_form.collapsed';

  function collapsed() {
    try {
      return JSON.parse(localStorage.getItem(COLLAPSED)) || [];
    } catch {
      return [];
    }
  }

  /** Key of the section of a card_header toggle: form id and section id. */
  const sectionKey = btn => `${btn.closest('form').id}:${btn.closest('.card-header').id}`;

  /** Shows or hides the surnames of the children, from the button of their
   * column heading. */
  function showSurnames(btn, show) {
    btn.closest('.card-body').classList.toggle('sn-hidden', !show);
    btn.setAttribute('aria-pressed', show);
    btn.querySelector('i').classList.replace(show ? 'fa-eye' : 'fa-eye-slash', show ? 'fa-eye-slash' : 'fa-eye');
  }

  const PERSON_PART = /^(.*?)_?(fn|first_name|sn|surname|occ)$/;
  const DATE_PART = /^(.+)_(dd|mm|yyyy)$/;
  const EVENT_TYPE = 'select[id^="pevent_select"], select[id^="fevent_select"]';

  /** One-line summary of a section: the filled values of its fields, bold
   * when changed since the form opened. An event starts with its type, a
   * person reads "first name surname (number)", without the surname of its
   * placeholder (the father's), and a date reads day/month/year. */
  function summary(card) {
    const parts = [];
    const persons = {};
    let date = null;
    card.querySelectorAll(`input:not([type="hidden"], [type="radio"], [type="checkbox"]), textarea, ${EVENT_TYPE}`)
      .forEach(field => {
        if (field.closest('.d-none')) return;
        const opt = field.tagName === 'SELECT' && field.selectedOptions[0];
        const v = (opt ? (opt.value && opt.text) || '' : field.value).trim().replace(/\s+/g, ' ');
        const changed = opt ? !opt.defaultSelected : field.value !== field.defaultValue;
        const person = field.name?.match(PERSON_PART);
        const day = field.name?.match(DATE_PART);
        if (!day) date = null;
        if (v === '' || v === '0' || (person?.[2] === 'sn' && v === field.placeholder)) return;
        if (person) {
          const key = { first_name: 'fn', surname: 'sn' }[person[2]] ?? person[2];
          const p = persons[person[1]] ??= parts[parts.push({ fn: '', sn: '', occ: '' }) - 1];
          p[key] = v;
          p.changed ||= changed;
        } else if (day && date?.key === day[1]) {
          date.text += '/' + v;
          date.changed ||= changed;
        } else {
          const part = { text: v, changed };
          parts.push(part);
          if (day) date = Object.assign(part, { key: day[1] });
        }
      });
    return parts.flatMap((p, i) => {
      const text = p.text ?? `${p.fn} ${p.sn}`.trim() + (p.occ && ` (${p.occ})`);
      const node = p.changed ? Object.assign(document.createElement('b'), { textContent: text }) : text;
      return i ? [' · ', node] : [node];
    });
  }

  /** Collapses or expands the section of a card_header toggle, saving the
   * state unless restoring it. */
  function setSection(btn, collapse, save = true) {
    const header = btn.closest('.card-header');
    const card = header.parentElement;
    [...card.children].forEach(el => { if (el !== header) el.hidden = collapse; });
    btn.setAttribute('aria-expanded', String(!collapse));
    btn.querySelector('i').classList.toggle('fa-rotate-270', collapse);
    header.querySelector('[data-section-summary]').replaceChildren(...(collapse ? summary(card) : []));
    if (!save) return;
    const key = sectionKey(btn);
    const keys = collapsed().filter(k => k !== key);
    if (collapse) keys.push(key);
    try {
      localStorage.setItem(COLLAPSED, JSON.stringify(keys));
    } catch { /* storage unavailable */ }
  }

  function act(kind, action, btn) {
    if (action === 'add') return add(kind, btn);
    const list = listOf(KINDS[kind], btn);
    const row = btn.closest(`[data-${kind}]`);
    if (action === 'up' || action === 'down') {
      const other = action === 'up' ? row.previousElementSibling : row.nextElementSibling;
      if (other?.hasAttribute('data-' + kind)) {
        if (action === 'up') other.before(row); else other.after(row);
      }
      relabel(list, kind);
      (btn.hidden ? row.querySelector(`[data-${kind}-${action === 'up' ? 'down' : 'up'}]`) : btn).focus();
    } else {
      const target = row.nextElementSibling?.querySelector(`[data-${kind}-del]`)
        || list.parentElement.querySelector(`[data-${kind}-add]`);
      row.remove();
      relabel(list, kind);
      target?.focus();
    }
  }

  document.addEventListener('click', ev => {
    const section = ev.target.closest('[data-section]');
    if (section) return setSection(section, section.getAttribute('aria-expanded') === 'true');
    const sn = ev.target.closest('[data-sn-toggle]');
    if (sn) return showSurnames(sn, sn.getAttribute('aria-pressed') !== 'true');
    // the button of the navigation bar collapses all the sections, else expands them
    if (ev.target.closest('[data-sections]')) {
      const all = [...document.querySelectorAll('[data-section]')];
      const collapse = all.some(btn => btn.getAttribute('aria-expanded') === 'true');
      return all.forEach(btn => setSection(btn, collapse));
    }
    const godp = ev.target.closest('[data-witness-godp]');
    if (godp) return godparents(godp);
    for (const kind in KINDS) {
      for (const action of ACTIONS) {
        const btn = ev.target.closest(`[data-${kind}-${action}]`);
        if (btn) return act(kind, action, btn);
      }
    }
  });

  // Type selector of a personal event of updind.txt (selector_pevent).
  const PEVENT_TYPE = 'select[id^="pevent_select"]';
  document.addEventListener('change', ev => {
    if (ev.target.matches(PEVENT_TYPE)) setEvt(ev.target);
  });
  // A sex letter sets the sex selector and goes on to the next field;
  // the number field keeps only digits.
  document.addEventListener('beforeinput', ev => {
    const input = ev.target;
    if (!input.matches?.('[data-sex-occ]') || !ev.data || /^\d+$/.test(ev.data)) return;
    ev.preventDefault();
    const l = ev.data.trim().toLowerCase();
    const sex = l === input.dataset.male.toLowerCase() ? 'M'
      : l === input.dataset.female.toLowerCase() ? 'F'
      : { '?': 'N', n: 'N', m: 'M', h: 'M', f: 'F', w: 'F' }[l];
    if (!sex) return;
    input.nextElementSibling.value = sex;
    document.getElementById(input.dataset.sexOcc)?.focus();
  });

  /** Kind → map from "<list key>:<number>" to the number in page order. */
  function orders(form) {
    const maps = {};
    for (const [kind, k] of Object.entries(KINDS)) {
      const map = maps[kind] = new Map();
      const base = k.base ?? 1;
      if (k.all) {
        form.querySelectorAll(`[data-${kind}]`).forEach((row, i) =>
          map.set(':' + row.getAttribute('data-' + kind), i + base));
      } else {
        form.querySelectorAll(`[data-${k.list}]`).forEach(list => {
          const key = k.listKey ? k.listKey(list) : '';
          rows(list, kind).forEach((row, i) =>
            map.set(key + ':' + row.getAttribute('data-' + kind), i + base));
        });
      }
    }
    return maps;
  }

  /** Name of field name once the rows are renumbered. */
  function renumber(name, maps) {
    let m = WITNESS_FIELD.exec(name);
    if (m) {
      const e = maps.event.get(':' + m[1]) ?? m[1];
      const w = maps.witness.get(m[1] + ':' + m[2]) ?? m[2];
      return `e${e}_witn${w}${name.slice(m[0].length)}`;
    }
    for (const [kind, k] of Object.entries(KINDS)) {
      m = k.field?.exec(name);
      if (m) {
        const n = maps[kind].get((k.key ? k.key(m) : '') + ':' + m[2]);
        return n === undefined ? name : m[1] + n + name.slice(m[0].length);
      }
    }
    return name;
  }

  // formdata does not bubble: listen in the capture phase
  document.addEventListener('formdata', ev => {
    const maps = orders(ev.target);
    if (Object.values(maps).every(map => !map.size)) return;
    const fd = ev.formData;
    const entries = Array.from(fd.entries());
    entries.forEach(([name]) => fd.delete(name));
    entries.forEach(([name, v]) => fd.append(renumber(name, maps), v));
  }, true);

  function init() {
    Object.entries(KINDS).forEach(([kind, k]) =>
      document.querySelectorAll(`[data-${k.list}]`).forEach(list => relabel(list, kind)));
    document.querySelectorAll(PEVENT_TYPE).forEach(setEvt);
    // the surnames of the children show when one differs from the father's
    document.querySelectorAll('[data-sn-toggle]').forEach(btn => showSurnames(btn,
      [...btn.closest('.card-body').querySelectorAll('.child-sn input')]
        .some(input => input.value && input.value !== input.placeholder)));
    // an empty event invites to type one, the header button adding the next
    document.querySelectorAll('.card-header [data-event-add]').forEach(btn => {
      if (!rows(listOf(KINDS.event, btn), 'event').length) add('event', btn, false);
    });
    const keys = collapsed();
    document.querySelectorAll('[data-section]').forEach(btn => {
      if (keys.includes(sectionKey(btn))) setSection(btn, true, false);
    });
  }

  // A link to a collapsed section (navigation bar) expands it.
  window.addEventListener('hashchange', () => {
    const btn = document.getElementById(location.hash.slice(1))?.querySelector('[data-section]');
    if (btn?.getAttribute('aria-expanded') === 'false') setSection(btn, false);
  });
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
