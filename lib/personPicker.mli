open Config
module Driver = Geneweb_db.Driver

val places : config -> Driver.base -> Driver.person -> string * string
(** Place of birth and place of death of a person, those of its baptism and of
    its burial in their absence, as written in the base; empty when unknown or
    when the user may not see its dates. *)

val family_json :
  ?persons:(string * Driver.person) list ->
  ?places:string list ->
  config ->
  Driver.base ->
  string
(** [family_json ~persons ~places conf base] JSON text, for a script element of
    an update form, of what its fields do not tell of the family:
    [{"persons":{"fn|sn|oc":{…}},"places":["…"]}]. [persons] are the persons
    linked by the form, each with its key as written in the fields, and have the
    fields of an [exact=1] lookup but their relatives; [places] are other places
    of the family. *)

val lookup_print : config -> Driver.base -> unit
(** [lookup_print conf base] HTTP entry point for [m=PNOC_LOOKUP]. Writes a JSON
    response of the form [[{"fn":"…","sn":"…","oc":N,"label":"…"}, …]]:

    - [exact=1] with [fn], [sn], [oc] (default 0), or with [i] — the person of
      this key or of this index, with all the fields of the search below, in a
      list of 0 or 1 element. When [fn] or [sn] is "?", [oc] is the person
      index, as in [Update.insert_person]. The person, not its relatives, has
      also ["birth_place"] and ["death_place"] (see {!places}).
    - [keys=fn1.oc1.sn1;fn2.oc2.sn2…] — the persons of the existing keys.
    - otherwise [q=…&n=…] — search of the persons, answered as
      [{"persons":[…],"truncated":b}]. [q] is ["surname/first names/occ year"],
      first names, occurrence number and year optional. The surname is a prefix
      of the surname without particle, case nor accents
      ({!Geneweb_db.Dict.Surname_search}; the surname as typed with an index
      written before it), each word of the first names a prefix of a word of the
      first name, the year a prefix of the year of birth or death, the
      occurrence number the one of the person. The persons of a surname are
      sorted by first name, then the homonyms by date of birth, or else of
      death, the undated ones last. At most [n] persons (default 20, max 200),
      [truncated] when others match. Each person has also ["i"], ["acc"] (its
      URL parameters), ["name"], ["dates"] (years), ["birth"] and ["death"]
      (short dates, HTML), ["father"] and ["mother"] ([null] if unknown) and
      ["spouses"], these relatives with the same fields but their own relatives,
      only ["i"], ["acc"], ["name"] and ["dates"] when they cannot be picked.
      Hidden persons are left out and relatives masked as anywhere else.

    Response [Content-type: application/json; charset=utf-8]. *)
