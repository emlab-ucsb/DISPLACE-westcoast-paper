%% File: `icesjms.bst'
%% Reference list in the ICES Journal of Marine Science (Oxford SCIMED)
%% style, for natbib author-year citations. Modified from plainnat.bst
%% (Patrick W Daly, LPPL); the label and sorting code is plainnat's.
%%
%% Reference list (as typeset in ICES JMS):
%%   Surname Initials (no dots); up to three authors, else first three
%%     followed by et al.; authors separated by commas.
%%   Article: Authors. Title. Abbrev J Year;Vol:pages. https://doi.org/...
%%     (italic journal, bold volume, end page shortened: 1424--35).
%%   Report/book/manual: Authors. Title. Address: Publisher, Year. DOI/URL
%%   Online: Authors. Title. Publisher, Year. URL (d Month yyyy, date last
%%     accessed).
%% Journal names are abbreviated by journal.abbrev below (names not in the
%% list are printed as in the .bib file).

ENTRY
  { address
    author
    booktitle
    chapter
    doi
    eid
    edition
    editor
    howpublished
    institution
    isbn
    issn
    journal
    key
    month
    note
    number
    organization
    pages
    publisher
    school
    series
    title
    type
    url
    urldate
    volume
    year
  }
  {}
  { label extra.label sort.label short.list }

INTEGERS { output.state before.all mid.sentence after.sentence after.block
           ends.with.url }

FUNCTION {init.state.consts}
{ #0 'before.all :=
  #1 'mid.sentence :=
  #2 'after.sentence :=
  #3 'after.block :=
}

STRINGS { s t u pubstr }

FUNCTION {output.nonnull}
{ 's :=
  output.state mid.sentence =
    { ", " * write$ }
    { output.state after.block =
        { add.period$ write$
          newline$
          "\newblock " write$
        }
        { output.state before.all =
            'write$
            { add.period$ " " * write$ }
          if$
        }
      if$
      mid.sentence 'output.state :=
    }
  if$
  s
}

FUNCTION {output}
{ duplicate$ empty$
    'pop$
    'output.nonnull
  if$
}

FUNCTION {output.check}
{ 't :=
  duplicate$ empty$
    { pop$ "empty " t * " in " * cite$ * warning$ }
    'output.nonnull
  if$
}

FUNCTION {fin.entry}
{ ends.with.url
    'skip$
    'add.period$
  if$
  write$
  newline$
}

FUNCTION {new.block}
{ output.state before.all =
    'skip$
    { after.block 'output.state := }
  if$
}

FUNCTION {not}
{   { #0 }
    { #1 }
  if$
}

FUNCTION {and}
{   'skip$
    { pop$ #0 }
  if$
}

FUNCTION {or}
{   { pop$ #1 }
    'skip$
  if$
}

FUNCTION {field.or.null}
{ duplicate$ empty$
    { pop$ "" }
    'skip$
  if$
}

FUNCTION {emphasize}
{ duplicate$ empty$
    { pop$ "" }
    { "\emph{" swap$ * "}" * }
  if$
}

INTEGERS { nameptr namesleft numnames }

% Surname Initials, comma separated; more than three: first three et al.
FUNCTION {format.names}
{ 's :=
  #1 'nameptr :=
  s num.names$ 'numnames :=
  numnames #3 >
    { #3 'namesleft := }
    { numnames 'namesleft := }
  if$
    { namesleft #0 > }
    { s nameptr "{vv~}{ll}{ f{}}{ jj}" format.name$ 't :=
      nameptr #1 >
        { t "others" =
            { " \emph{et~al.}" * }
            { ", " * t * }
          if$
        }
        't
      if$
      nameptr #1 + 'nameptr :=
      namesleft #1 - 'namesleft :=
    }
  while$
  numnames #3 >
    { " \emph{et~al.}" * }
    'skip$
  if$
}

FUNCTION {format.key}
{ empty$
    { key field.or.null }
    { "" }
  if$
}

FUNCTION {format.authors}
{ author empty$
    { "" }
    { author format.names }
  if$
}

FUNCTION {format.editors}
{ editor empty$
    { "" }
    { editor format.names
      editor num.names$ #1 >
        { " (eds)" * }
        { " (ed.)" * }
      if$
    }
  if$
}

FUNCTION {format.title}
{ title empty$
    { "" }
    { title }
  if$
}

FUNCTION {format.btitle}
{ title emphasize
}

% ---- Journal abbreviations (ISO 4, as used by ICES JMS) -------------------
FUNCTION {journal.abbrev}
{ 's :=
  s "Biological Conservation" = { "Biol Conserv" } {
  s "Canadian Journal of Fisheries and Aquatic Sciences" = { "Can J Fish Aquat Sci" } {
  s "Ecological Applications" = { "Ecol Appl" } {
  s "Environmental Biology of Fishes" = { "Environ Biol Fishes" } {
  s "Environmental Development" = { "Environ Dev" } {
  s "Federal Register. Vol. 90, no. 18" = { "Fed Regist" } {
  s "Federal Register" = { "Fed Regist" } {
  s "Fish and Fisheries" = { "Fish Fish" } {
  s "Fisheries Research" = { "Fish Res" } {
  s "Fishery Bulletin" = { "Fish Bull" } {
  s "Frontiers in Marine Science" = { "Front Mar Sci" } {
  s "ICES Journal of Marine Science" = { "ICES J Mar Sci" } {
  s "Journal of Benefit-Cost Analysis" = { "J Benefit Cost Anal" } {
  s "Journal of Environmental Management" = { "J Environ Manage" } {
  s "Marine Policy" = { "Mar Policy" } {
  s "Marine and Coastal Fisheries" = { "Mar Coast Fish" } {
  s "Nature Communications" = { "Nat Commun" } {
  s "Ocean \& Coastal Management" = { "Ocean Coast Manag" } {
  s "PLOS Climate" = { "PLOS Clim" } {
  s "PLOS ONE" = { "PLoS One" } {
  s "Proceedings of the National Academy of Sciences" = { "Proc Natl Acad Sci USA" } {
  s "Renewable and Sustainable Energy Reviews" = { "Renew Sustain Energy Rev" } {
  s "Science Advances" = { "Sci Adv" } {
  s "Science of The Total Environment" = { "Sci Total Environ" } {
  s "Science of the Total Environment" = { "Sci Total Environ" } {
  s
  } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$
  } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$
  } if$
}

% ---- Pages: en dash, end page shortened (1424-1435 -> 1424--35) -----------
FUNCTION {is.digits}
{ 't :=
  t empty$
    { #0 }
    { #1 'nameptr :=
        { t empty$ not nameptr and }
        { t #1 #1 substring$ 'u :=
          u chr.to.int$ #48 < u chr.to.int$ #57 > or
            { #0 'nameptr := }
            'skip$
          if$
          t #2 global.max$ substring$ 't :=
        }
      while$
      nameptr
    }
  if$
}

STRINGS { pfirst plast }

FUNCTION {format.page.range}
{ 't :=
  "" 'pfirst :=
  "" 'plast :=
  % split at the first "-", skip any further dashes
    { t empty$ not }
    { t #1 #1 substring$ "-" =
        { t #2 global.max$ substring$ 't :=
            { t #1 #1 substring$ "-" = }
            { t #2 global.max$ substring$ 't := }
          while$
          t 'plast :=
          "" 't :=
        }
        { pfirst t #1 #1 substring$ * 'pfirst :=
          t #2 global.max$ substring$ 't :=
        }
      if$
    }
  while$
  plast empty$
    { pfirst }
    { pfirst is.digits plast is.digits and
      pfirst text.length$ plast text.length$ = and
        { pfirst 't :=
          plast 'u :=
            { u text.length$ #1 >
              t #1 #1 substring$ u #1 #1 substring$ = and }
            { t #2 global.max$ substring$ 't :=
              u #2 global.max$ substring$ 'u :=
            }
          while$
          pfirst "--" * u *
        }
        { pfirst "--" * plast * }
      if$
    }
  if$
}

FUNCTION {format.year}
{ year empty$
    { "empty year in " cite$ * warning$ "" }
    { year extra.label * }
  if$
}

% Abbrev J Year;Vol:pages
FUNCTION {format.journal.ref}
{ journal empty$
    { "empty journal in " cite$ * warning$ "" }
    { "\emph{" journal journal.abbrev * "}" * }
  if$
  " " * format.year *
  volume empty$
    { pages empty$
        'skip$
        { ":" * pages format.page.range * }
      if$
    }
    { ";\textbf{" * volume * "}" *
      pages empty$
        { eid empty$
            'skip$
            { ":" * eid * }
          if$
        }
        { ":" * pages format.page.range * }
      if$
    }
  if$
}

% Address: Publisher, Year (publisher may be institution or organization)
FUNCTION {format.pub.year}
{ 's :=
  address empty$
    { s }
    { s empty$
        { address }
        { address ": " * s * }
      if$
    }
  if$
  duplicate$ empty$
    { pop$ format.year }
    { ", " * format.year * }
  if$
}

STRINGS { mname }

FUNCTION {format.urldate}
{ urldate empty$
    { "" }
    { urldate text.length$ #10 <
        { urldate }
        { urldate #6 #2 substring$ 'u :=
          u "01" = { "January" } {
          u "02" = { "February" } {
          u "03" = { "March" } {
          u "04" = { "April" } {
          u "05" = { "May" } {
          u "06" = { "June" } {
          u "07" = { "July" } {
          u "08" = { "August" } {
          u "09" = { "September" } {
          u "10" = { "October" } {
          u "11" = { "November" } {
          u "12" = { "December" } { u }
          if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$ } if$
          'mname :=
          urldate #9 #1 substring$ "0" =
            { urldate #10 #1 substring$ }
            { urldate #9 #2 substring$ }
          if$
          " " * mname * " " * urldate #1 #4 substring$ *
        }
      if$
    }
  if$
}

FUNCTION {is.url}
{ duplicate$ empty$
    { pop$ #0 }
    { #1 #4 substring$ "http" = }
  if$
}

% DOI if present, else the url field, else a URL in howpublished; online
% sources (no DOI) carry the access date.
FUNCTION {format.link}
{ doi empty$
    { url empty$
        { howpublished is.url
            { howpublished }
            { "" }
          if$
        }
        { url }
      if$
      duplicate$ empty$
        'skip$
        { "\url{" swap$ * "}" *
          urldate empty$
            { #1 'ends.with.url := }
            { " (" * format.urldate * ", date last accessed)" * }
          if$
        }
      if$
    }
    { "\url{https://doi.org/" doi * "}" *
      #1 'ends.with.url :=
    }
  if$
}

FUNCTION {output.link}
{ format.link duplicate$ empty$
    'pop$
    { new.block output.nonnull }
  if$
}

FUNCTION {format.full.names}
{'s :=
  #1 'nameptr :=
  s num.names$ 'numnames :=
  numnames 'namesleft :=
    { namesleft #0 > }
    { s nameptr
      "{vv~}{ll}" format.name$ 't :=
      nameptr #1 >
        {
          namesleft #1 >
            { ", " * t * }
            {
              numnames #2 >
                { "," * }
                'skip$
              if$
              t "others" =
                { " et~al." * }
                { " and " * t * }
              if$
            }
          if$
        }
        't
      if$
      nameptr #1 + 'nameptr :=
      namesleft #1 - 'namesleft :=
    }
  while$
}

FUNCTION {author.editor.full}
{ author empty$
    { editor empty$
        { "" }
        { editor format.full.names }
      if$
    }
    { author format.full.names }
  if$
}

FUNCTION {author.full}
{ author empty$
    { "" }
    { author format.full.names }
  if$
}

FUNCTION {editor.full}
{ editor empty$
    { "" }
    { editor format.full.names }
  if$
}

FUNCTION {make.full.names}
{ type$ "book" =
  type$ "inbook" =
  or
    'author.editor.full
    { type$ "proceedings" =
        'editor.full
        'author.full
      if$
    }
  if$
}


FUNCTION {output.bibitem}
{ newline$
  "\bibitem[" write$
  label write$
  ")" make.full.names duplicate$ short.list =
     { pop$ }
     { * }
   if$
  "]{" * write$
  cite$ write$
  "}" write$
  newline$
  ""
  before.all 'output.state :=
  #0 'ends.with.url :=
}

FUNCTION {output.authors.or.editors}
{ author empty$
    { format.editors output
      editor format.key output
    }
    { format.authors output.nonnull }
  if$
}

FUNCTION {article.journal}
{ output.bibitem
  format.authors "author" output.check
  author format.key output
  new.block
  format.title "title" output.check
  new.block
  format.journal.ref output.nonnull
  output.link
  fin.entry
}

FUNCTION {book}
{ output.bibitem
  output.authors.or.editors
  new.block
  format.btitle "title" output.check
  edition empty$
    'skip$
    { new.block edition " edn" * output.nonnull }
  if$
  new.block
  publisher format.pub.year output.nonnull
  output.link
  fin.entry
}

FUNCTION {inbook} { book }

FUNCTION {incollection}
{ output.bibitem
  format.authors "author" output.check
  new.block
  format.title "title" output.check
  new.block
  "In: " format.editors duplicate$ empty$
    { pop$ }
    { * ", " * }
  if$
  booktitle emphasize * output.nonnull
  publisher format.pub.year output.nonnull
  pages empty$
    'skip$
    { pages format.page.range output.nonnull }
  if$
  output.link
  fin.entry
}

FUNCTION {inproceedings} { incollection }

FUNCTION {conference} { incollection }

FUNCTION {report.like}
{ 'pubstr :=
  output.bibitem
  output.authors.or.editors
  new.block
  format.title "title" output.check
  howpublished empty$ howpublished is.url or
    'skip$
    { new.block howpublished output.nonnull }
  if$
  note empty$
    'skip$
    { new.block note output.nonnull }
  if$
  new.block
  pubstr format.pub.year output.nonnull
  output.link
  fin.entry
}

FUNCTION {article}
{ journal empty$
    { publisher field.or.null report.like }
    'article.journal
  if$
}

FUNCTION {techreport}
{ institution field.or.null report.like }

FUNCTION {manual}
{ organization empty$
    { publisher field.or.null }
    { organization }
  if$
  report.like
}

FUNCTION {misc}
{ publisher field.or.null report.like }

FUNCTION {booklet} { misc }

FUNCTION {unpublished} { misc }

FUNCTION {proceedings} { book }

FUNCTION {mastersthesis}
{ school field.or.null report.like }

FUNCTION {phdthesis}
{ school field.or.null report.like }

FUNCTION {default.type} { misc }

MACRO {jan} {"January"}
MACRO {feb} {"February"}
MACRO {mar} {"March"}
MACRO {apr} {"April"}
MACRO {may} {"May"}
MACRO {jun} {"June"}
MACRO {jul} {"July"}
MACRO {aug} {"August"}
MACRO {sep} {"September"}
MACRO {oct} {"October"}
MACRO {nov} {"November"}
MACRO {dec} {"December"}

READ

FUNCTION {sortify}
{ purify$
  "l" change.case$
}

INTEGERS { len }

FUNCTION {chop.word}
{ 's :=
  'len :=
  s #1 len substring$ =
    { s len #1 + global.max$ substring$ }
    's
  if$
}

FUNCTION {format.lab.names}
{ 's :=
  s #1 "{vv~}{ll}" format.name$
  s num.names$ duplicate$
  #2 >
    { pop$ " et~al." * }
    { #2 <
        'skip$
        { s #2 "{ff }{vv }{ll}{ jj}" format.name$ "others" =
            { " et~al." * }
            { " and " * s #2 "{vv~}{ll}" format.name$ * }
          if$
        }
      if$
    }
  if$
}

FUNCTION {author.key.label}
{ author empty$
    { key empty$
        { cite$ #1 #3 substring$ }
        'key
      if$
    }
    { author format.lab.names }
  if$
}

FUNCTION {author.editor.key.label}
{ author empty$
    { editor empty$
        { key empty$
            { cite$ #1 #3 substring$ }
            'key
          if$
        }
        { editor format.lab.names }
      if$
    }
    { author format.lab.names }
  if$
}

FUNCTION {author.key.organization.label}
{ author empty$
    { key empty$
        { organization empty$
            { cite$ #1 #3 substring$ }
            { "The " #4 organization chop.word #3 text.prefix$ }
          if$
        }
        'key
      if$
    }
    { author format.lab.names }
  if$
}

FUNCTION {editor.key.organization.label}
{ editor empty$
    { key empty$
        { organization empty$
            { cite$ #1 #3 substring$ }
            { "The " #4 organization chop.word #3 text.prefix$ }
          if$
        }
        'key
      if$
    }
    { editor format.lab.names }
  if$
}

FUNCTION {calc.short.authors}
{ type$ "book" =
  type$ "inbook" =
  or
    'author.editor.key.label
    { type$ "proceedings" =
        'editor.key.organization.label
        { type$ "manual" =
            'author.key.organization.label
            'author.key.label
          if$
        }
      if$
    }
  if$
  'short.list :=
}

FUNCTION {calc.label}
{ calc.short.authors
  short.list
  "("
  *
  year duplicate$ empty$
  short.list key field.or.null = or
     { pop$ "" }
     'skip$
  if$
  *
  'label :=
}

FUNCTION {sort.format.names}
{ 's :=
  #1 'nameptr :=
  ""
  s num.names$ 'numnames :=
  numnames 'namesleft :=
    { namesleft #0 > }
    {
      s nameptr "{vv{ } }{ll{ }}{  ff{ }}{  jj{ }}" format.name$ 't :=
      nameptr #1 >
        {
          "   "  *
          namesleft #1 = t "others" = and
            { "zzzzz" * }
            { numnames #2 > nameptr #2 = and
                { "zz" * year field.or.null * "   " * }
                'skip$
              if$
              t sortify *
            }
          if$
        }
        { t sortify * }
      if$
      nameptr #1 + 'nameptr :=
      namesleft #1 - 'namesleft :=
    }
  while$
}

FUNCTION {sort.format.title}
{ 't :=
  "A " #2
    "An " #3
      "The " #4 t chop.word
    chop.word
  chop.word
  sortify
  #1 global.max$ substring$
}

FUNCTION {author.sort}
{ author empty$
    { key empty$
        { "to sort, need author or key in " cite$ * warning$
          ""
        }
        { key sortify }
      if$
    }
    { author sort.format.names }
  if$
}

FUNCTION {author.editor.sort}
{ author empty$
    { editor empty$
        { key empty$
            { "to sort, need author, editor, or key in " cite$ * warning$
              ""
            }
            { key sortify }
          if$
        }
        { editor sort.format.names }
      if$
    }
    { author sort.format.names }
  if$
}

FUNCTION {author.organization.sort}
{ author empty$
    { organization empty$
        { key empty$
            { "to sort, need author, organization, or key in " cite$ * warning$
              ""
            }
            { key sortify }
          if$
        }
        { "The " #4 organization chop.word sortify }
      if$
    }
    { author sort.format.names }
  if$
}

FUNCTION {editor.organization.sort}
{ editor empty$
    { organization empty$
        { key empty$
            { "to sort, need editor, organization, or key in " cite$ * warning$
              ""
            }
            { key sortify }
          if$
        }
        { "The " #4 organization chop.word sortify }
      if$
    }
    { editor sort.format.names }
  if$
}


FUNCTION {presort}
{ calc.label
  label sortify
  "    "
  *
  type$ "book" =
  type$ "inbook" =
  or
    'author.editor.sort
    { type$ "proceedings" =
        'editor.organization.sort
        { type$ "manual" =
            'author.organization.sort
            'author.sort
          if$
        }
      if$
    }
  if$
  "    "
  *
  year field.or.null sortify
  *
  "    "
  *
  cite$
  *
  #1 entry.max$ substring$
  'sort.label :=
  sort.label *
  #1 entry.max$ substring$
  'sort.key$ :=
}

ITERATE {presort}

SORT

STRINGS { longest.label last.label next.extra }

INTEGERS { longest.label.width last.extra.num number.label }

FUNCTION {initialize.longest.label}
{ "" 'longest.label :=
  #0 int.to.chr$ 'last.label :=
  "" 'next.extra :=
  #0 'longest.label.width :=
  #0 'last.extra.num :=
  #0 'number.label :=
}

FUNCTION {forward.pass}
{ last.label label =
    { last.extra.num #1 + 'last.extra.num :=
      last.extra.num int.to.chr$ 'extra.label :=
    }
    { "a" chr.to.int$ 'last.extra.num :=
      "" 'extra.label :=
      label 'last.label :=
    }
  if$
  number.label #1 + 'number.label :=
}

FUNCTION {reverse.pass}
{ next.extra "b" =
    { "a" 'extra.label := }
    'skip$
  if$
  extra.label 'next.extra :=
  extra.label
  duplicate$ empty$
    'skip$
    { "{\natexlab{" swap$ * "}}" * }
  if$
  'extra.label :=
  label extra.label * 'label :=
}

EXECUTE {initialize.longest.label}

ITERATE {forward.pass}

REVERSE {reverse.pass}

FUNCTION {bib.sort.order}
{ sort.label  'sort.key$ :=
}

ITERATE {bib.sort.order}

SORT

FUNCTION {begin.bib}
{   preamble$ empty$
    'skip$
    { preamble$ write$ newline$ }
  if$
  "\begin{thebibliography}{" number.label int.to.str$ * "}" *
  write$ newline$
  "\providecommand{\natexlab}[1]{#1}"
  write$ newline$
  "\providecommand{\url}[1]{\texttt{#1}}"
  write$ newline$
  "\expandafter\ifx\csname urlstyle\endcsname\relax"
  write$ newline$
  "  \providecommand{\doi}[1]{doi: #1}\else"
  write$ newline$
  "  \providecommand{\doi}{doi: \begingroup \urlstyle{rm}\Url}\fi"
  write$ newline$
}

EXECUTE {begin.bib}

EXECUTE {init.state.consts}

ITERATE {call.type$}

FUNCTION {end.bib}
{ newline$
  "\end{thebibliography}" write$ newline$
}

EXECUTE {end.bib}
