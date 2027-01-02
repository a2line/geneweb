/**
 * place_input.js — place fields of the update forms (place_input macro of
 * upd_utils.txt). A place field holds the place as stored, "[subplace] -
 * place", or typed "subplace|place"; the server composes it with its
 * subplace field (Place.of_input), whose data-place is the id of the place
 * field. Below them, the place recorded is shown while it differs from the
 * place field, above the suggestions. autocomplete.js completes the place
 * of the place field, and in the subplace field the places with a subplace
 * of the place typed, all of them from the focus on. An empty place field
 * offers the places of the family, the most used first: those of the form and
 * of the persons it links (PersonPicker.linked), and those of upd_family.
 */
;(function () {
  'use strict';

  // "[subplace] - ", with a hyphen, an en dash or an em dash (Dict.suburb)
  const SUBPLACE = /^\[[^\]]*\] *[-–—] *(?=\S)/;

  /** Offset of the place in a value, after its subplace. */
  const placeStart = v => {
    const m = SUBPLACE.exec(v);
    return m ? m[0].length : v.indexOf('|') + 1;
  };

  const compose = (s, p) => {
    s = s.replace(/[[\]]/g, '').trim();
    p = p.trim();
    return !s ? p : !p ? s : `[${s}] - ${p}`;
  };

  /** The subplace and the place of a place recorded. */
  const split = v => {
    const m = SUBPLACE.exec(v);
    return m ? [v.slice(1, v.indexOf(']')).trim(), v.slice(m[0].length)] : ['', v];
  };

  /** The place recorded from a place and a subplace (Place.of_input). */
  const recorded = (place, sub) => {
    place = place.trim();
    sub = sub.trim();
    if (SUBPLACE.test(place)) return sub ? compose(sub, place.slice(placeStart(place))) : place;
    const i = place.indexOf('|');
    return i < 0 ? compose(sub, place) : compose(sub || place.slice(0, i), place.slice(i + 1));
  };

  const placeOf = sub => document.getElementById(sub.dataset.place);

  /** The dropdown opens under the place recorded, when shown. */
  const below = input => {
    const view = document.getElementById((input.dataset.place || input.id) + '_view');
    return view && !view.hidden ? view : input;
  };

  document.addEventListener('input', e => {
    const t = e.target;
    const sub = 'place' in t.dataset ? t : t.id && document.getElementById(t.id + '_sub');
    const place = sub && placeOf(sub);
    const view = place && document.getElementById(place.id + '_view');
    if (!view) return;
    const value = recorded(place.value, sub.value);
    view.textContent = '→ ' + value;
    view.hidden = value === place.value.trim();
  });

  // ---- the places of the family ----

  // Persons whose places are not counted, although offered those of the family
  const OTHERS = '[data-witness], [data-relation]';

  let more;
  /** The places given by the server: those of the parents of the person. */
  const given = () => more ??=
    JSON.parse(document.getElementById('upd_family')?.textContent || '{}').places || [];

  /** The places of the family but the one of a field, with their distance to
   * it: first those above it, the nearest one first, then those below. The
   * fields of a person to create are hidden and not recorded once linked. */
  function familyPlaces(input) {
    const values = [];
    let at = 0;
    document.querySelectorAll('input[data-place], select[id$="_p_selct"]').forEach(el => {
      if (el.dataset.place === input.id) at = values.length;
      else if (el.closest(OTHERS)) return;
      else if (el.tagName === 'SELECT') {
        const p = window.PersonPicker?.linked(el);
        if (p) values.push(p.birth_place, p.death_place);
      } else if (!el.closest('[id$="_p_selct_data"][hidden]')) {
        values.push(recorded(placeOf(el).value, el.value));
      }
    });
    values.push(...given());
    return values
      .map((value, i) => ({ value, far: i < at ? at - i : values.length + i }))
      .filter(e => e.value);
  }

  /** Count a text under its key, with its spellings and its least distance. */
  function count(map, key, text, far) {
    const e = map.get(key) || { count: 0, far, spellings: new Map() };
    e.count++;
    e.far = Math.min(e.far, far);
    e.spellings.set(text, (e.spellings.get(text) || 0) + 1);
    map.set(key, e);
    return e;
  }

  const bySpelling = ({ spellings }) =>
    [...spellings.keys()].sort((a, b) => spellings.get(b) - spellings.get(a));

  /** The places of the family for a field, the most used first, then the
   * nearest. Under each, its subplaces and the place alone, not counted if
   * never written so; only the latter in a field which has a subplace. The
   * spellings differing by case, accents or hyphens are counted together, the
   * official one being kept, or else the most used. */
  function start(input) {
    const { fold } = window.GenewebAutocomplete.util;
    const { mark } = window.AC_ADAPTERS.datalist_places;
    const places = new Map();
    for (const { value, far } of familyPlaces(input)) {
      const [sub, place] = split(value);
      const p = count(places, fold(place), place, far);
      count(p.subs ??= new Map(), fold(sub), sub, far);
    }
    const order = (a, b) => b.count - a.count || a.far - b.far;
    const alone = placeStart(input.value) > 0
      || document.getElementById(input.id + '_sub').value.trim() !== '';
    return [...places.values()].sort(order).flatMap(p => {
      const names = bySpelling(p);
      const place = names.find(name => mark?.(name, input)) ?? names[0];
      if (alone) return [{ value: place, match: place, count: p.count }];
      if (!p.subs.has('')) p.subs.set('', { count: 0, spellings: new Map([['', 0]]) });
      return [...p.subs.values()].sort(order).map(s => {
        const [sub] = bySpelling(s);
        return {
          value: compose(sub, place), match: `${place} ${sub}`, count: s.count, about: place
        };
      });
    });
  }

  window.AC_ADAPTERS = Object.assign(window.AC_ADAPTERS || {}, {
    datalist_places: {
      below,
      start,
      autocomplete: 'off',
      term: input => input.value.slice(placeStart(input.value)),
      pick: (input, value) => {
        input.value = input.value.slice(0, placeStart(input.value)) + value;
      }
    },
    datalist_subplaces: {
      below,
      autocomplete: 'off',
      context: input => {
        const place = placeOf(input);
        return place ? place.value.slice(placeStart(place.value)) : '';
      },
      pick: (input, value) => {
        if (!SUBPLACE.test(value)) {
          input.value = value;
          return;
        }
        const [subplace, rest] = split(value);
        input.value = subplace;
        const place = placeOf(input);
        if (place && !place.value.slice(placeStart(place.value)).trim()) place.value = rest;
      }
    }
  });
})();
