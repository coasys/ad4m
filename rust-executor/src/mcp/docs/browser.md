<!-- Made by scripts/agent-docs.mjs of coasys/coasys-browser@7dadf83f8e32050347256a3e1bc5c1a4235885bb. Do not change it by hand. -->
<!-- topic: views -->
# Writing a view for the Coasys Browser

A view says how things of one class are drawn in the Coasys Browser. It is a tree, written as text, with no code in it. It is a record in the space it is for.

Write it as a draft ("draft": true) unless your person told you to put it in: a draft is drawn for nobody until a person takes it, any other view at once for everybody in the space. How: get_documentation(topic="views/put"). Read that before you write one.

Pages, each asked for in the same way:
- views/put: how a view is put into a space, changed and taken away
- views/cards, views/rows: whole examples
- views/words: every word and function
- components: what it can be made of

## The form

```
VIEW
  FORMAT 1
  NAME "Books"
  USES ( PREFIX we, ADDRESS builtin:we )
  FOR Book
  BODY
    we:Column
      PROP ( NAME gap, VALUE "300" )
      ASK ( NAME books, OF ( VALUE Book ) )
      EACH
        ITEMS <local/books>
        AS book
        we:Card ( KEY <book/id>, we:text ( TEXT <book/title> ) )
```

Children stand below their node, indented by two spaces, or in ( … ) on its line with commas between them. FORMAT is 1. FOR is the class, by its name in describe_perspective. USES gives a library a prefix.

- ASK ( NAME books, OF ( VALUE Book ), ORDER ( OBJECT ( ENTRY ( NAME lastRead, VALUE asc ) ) ) ) on a component loads all things; below it they are <local/books>. asc puts the earliest first, and those without a value at the front or the end: say it with IF.
- EACH has ITEMS, AS and one component. A field of the item is <book/title>, its address <book/id>.
- A value is VALUE "text", VALUE 5, VALUE true, VALUE <book/title>, or EXPR "…" with an expression.
- An expression uses dots: book.title, local.books, a ? b : c, && || ! == <, and `words ${book.title}`. Lists: local.books.filter(b, b.lastRead != null), .map(b, …), .exists(b, …), count(list). Dates are texts like 2026-12-31 and compare with <. today({ days: 0 }) is today, today({ days: 7 }) in a week. There is no other date function.
- TEXT "words" or TEXT <book/title> or TEXT ( EXPR "…" ) is text inside a component.
- A press: ON ( EVENT click ) with DO and in it SEND ( OP record.update, ARGS ( ARG Book, ARG <book/id>, ARG ( OBJECT ( ENTRY ( NAME lastRead, EXPR "today({ days: 0 })" ) ) ) ) ). Also record.create ( kind, object ) and record.delete ( kind, id ). There is nothing else to send. VALUE null empties a field: only for a button whose words say that.

## The rules

- Only described components and properties. No script, no CSS file.
- Only classes and properties the space has: a wrong name is drawn as nothing, without a word.
- Pictures come from https addresses.

(From coasys-browser 7dadf83f8. A browser of another version can have a few parts more or less; for one it does not have it draws a sentence.)
<!-- topic: views/put -->
# Putting a view into a space

<space> is the perspective_id, from list_perspectives.

1. describe_perspective(perspective_id="<space>"). If it has no class View with the class_uri coasys://browser/View, register it: add_model(perspective_id="<space>", class_name="View", shacl_json="<JSON>"). shacl_json is a string: the JSON of get_documentation(topic="views/class") as text, unchanged.
2. instance_create(perspective_id="<space>", class_name="View", properties={"name": "Books on a shelf", "whatFor": "one sentence", "key": "books-on-a-shelf", "version": 1, "draft": true, "madeWith": "your model", "body": "<the whole text>"}). properties is an object, and there is no parent.

With "draft": true it is a proposal: nobody sees it drawn until a person looks at it on the DNA page of the space and puts it in. Without draft it is drawn for everybody in the space at once. So write a draft, unless the person you work for told you to put it in.

To change a view, never update the record. Create another one with the same key, the next version and the whole new text. instance_query(perspective_id="<space>", class_name="View") shows what is there; of one key the highest version counts. To take it away, create the next version with "gone": true and no body.

The node does not check the text. A view that can not be read is left out, and only the page of the space says why. Read yours once more against the form before you write it. At most 100,000 letters and 4,000 nodes. Not FOR PERSPECTIVE, NEIGHBOURHOOD, NODE, GROUP, RECORD, BAR, DESCRIPTION, person, view or *: these are the browser's own.

## How the browser treats it

A view from a space is never trusted. The browser checks it, and leaves out what it may not have. It sends nothing by itself: when somebody presses a button, the browser asks that person in its own words first. A view of the person's own comes before the space's, and that before the browser's.
<!-- topic: views/cards -->
# Examples of views: cards

All things of a class as cards in a grid, with a button:

```
VIEW
  FORMAT 1
  NAME "Books on a shelf"
  WHAT_FOR "All books as cards, the one read last at the end"
  USES ( PREFIX we, ADDRESS builtin:we )
  FOR Book
  BODY
    we:Column
      PROP ( NAME width, VALUE "100%" )
      PROP ( NAME p, VALUE "600" )
      PROP ( NAME gap, VALUE "400" )
      ASK ( NAME books, OF ( VALUE Book ), ORDER ( OBJECT ( ENTRY ( NAME lastRead, VALUE asc ) ) ) )
      we:text ( PROP ( NAME variant, VALUE "heading-md" ), TEXT ( EXPR "`${count(local.books)} books`" ) )
      we:Grid
        PROP ( NAME minChildWidth, VALUE "240px" )
        PROP ( NAME gap, VALUE "400" )
        EACH
          ITEMS <local/books>
          AS book
          we:Card
            KEY <book/id>
            PROP ( NAME bg, VALUE "surface" )
            PROP ( NAME p, VALUE "400" )
            PROP ( NAME gap, VALUE "200" )
            IF
              TEST <book/cover>
              THEN
                we:image ( PROP ( NAME src, VALUE <book/cover> ), PROP ( NAME alt, VALUE <book/title> ), PROP ( NAME width, VALUE "100%" ), PROP ( NAME aspectRatio, VALUE "4/3" ) )
            we:text ( PROP ( NAME variant, VALUE "heading-sm" ), TEXT <book/title> )
            we:text ( PROP ( NAME color, VALUE "text-muted" ), TEXT <book/shelf> )
            IF
              TEST <book/lastRead>
              THEN
                we:timestamp ( PROP ( NAME value, VALUE <book/lastRead> ), PROP ( NAME relative, VALUE true ) )
              ELSE
                we:badge ( PROP ( NAME tone, VALUE "accent" ), TEXT "Not read yet" )
            we:button
              PROP ( NAME variant, VALUE "soft" )
              PROP ( NAME size, VALUE "sm" )
              ON ( EVENT click )
                DO
                  SEND ( OP record.update, ARGS ( ARG Book, ARG <book/id>, ARG ( OBJECT ( ENTRY ( NAME lastRead, EXPR "today({ days: 0 })" ) ) ) ) )
              TEXT "Read today"
      IF
        TEST ( EXPR "answered(local.booksStatus) && count(local.books) == 0" )
        THEN
          we:text ( PROP ( NAME color, VALUE "text-muted" ), TEXT "No books yet." )
```

A small card for one thing. A FRAGMENT has SIZE small (a card on a level) or large (one is in the thing), and is put into a space like a VIEW. The thing is it: <it/title> is its name, <it/at> its address, <it/state> where it is in its flow, and <it/fields/…> its fields, all as text:

```
FRAGMENT
  FORMAT 1
  NAME "Observation, small"
  SIZE small
  USES ( PREFIX we, ADDRESS builtin:we )
  FOR Observation
  BODY
    we:Row
      PROP ( NAME gap, VALUE "200" )
      PROP ( NAME ay, VALUE "center" )
      PROP ( NAME width, VALUE "100%" )
      PROP ( NAME height, VALUE "100%" )
      PROP ( NAME whiteSpace, VALUE "nowrap" )
      we:text ( PROP ( NAME variant, VALUE "footnote" ), PROP ( NAME fontWeight, VALUE "semibold" ), TEXT ( EXPR "`${it.fields.level} m · ${it.fields.clear == 'true' ? 'clear' : 'not clear'}`" ) )
      we:text ( PROP ( NAME variant, VALUE "footnote" ), PROP ( NAME color, VALUE "text-muted" ), TEXT <it/fields/tags> )
```
<!-- topic: views/rows -->
# Example of a view: rows, a form and a switch

```
VIEW
  FORMAT 1
  NAME "Who has what"
  WHAT_FOR "Open loans in rows, with a way to add one"
  USES ( PREFIX we, ADDRESS builtin:we )
  FOR Loan
  BODY
    we:Column
      PROP ( NAME width, VALUE "100%" )
      PROP ( NAME p, VALUE "600" )
      PROP ( NAME gap, VALUE "300" )
      LOCAL ( FIELD ( NAME draft, TYPE string, INITIAL ( VALUE "" ) ), FIELD ( NAME all, TYPE boolean, INITIAL ( VALUE false ) ) )
      ASK ( NAME loans, OF ( VALUE Loan ) )
      we:switch ( PROP ( NAME label, VALUE "Returned ones too" ), PROP ( NAME checked, VALUE <local/all> ), ON ( EVENT change, DO ( TOGGLE_LOCAL ( NAME all ) ) ) )
      we:Row
        PROP ( NAME gap, VALUE "200" )
        we:input ( PROP ( NAME placeholder, VALUE "What is lent?" ), PROP ( NAME value, VALUE <local/draft> ), ON ( EVENT input, DO ( SET_LOCAL ( NAME draft, VALUE <event/detail> ) ) ) )
        we:button
          PROP ( NAME disabled, EXPR "!trim(local.draft)" )
          ON ( EVENT click )
            DO
              SEND
                OP record.create
                ARGS ( ARG Loan, ARG ( OBJECT ( ENTRY ( NAME what, EXPR "trim(local.draft)" ), ENTRY ( NAME back, VALUE false ) ) ) )
                THEN ( RESET_LOCAL ( NAME draft ) )
          TEXT "Lend"
      EACH
        ITEMS ( EXPR "local.loans.filter(l, local.all || !l.back)" )
        AS loan
        we:Row
          KEY <loan/id>
          PROP ( NAME ax, VALUE "between" )
          PROP ( NAME ay, VALUE "center" )
          PROP ( NAME gap, VALUE "300" )
          we:text ( TEXT <loan/what> )
          we:badge ( PROP ( NAME tone, EXPR "loan.back ? 'success' : 'warning'" ), TEXT ( EXPR "loan.back ? 'back' : 'out'" ) )
```
<!-- topic: views/words -->
# The words of a view

All words of the text form, with what is not said by the word itself. For what most views need, get_documentation(topic="views") is enough.

## Definition
VIEW, FORMAT
USES: Binds a component prefix to the address of a catalog.
PREFIX, ADDRESS
FOR: what a view is for: a shape, or a kind of node. The browser picks a view by it.
BODY, PANEL, LANE, ID
CLOSED: a panel that is there but shut until something opens it.
## Nodes
PROP, NAME, TEXT, KEY
SLOT: The named slot of the parent component this node goes into.
THEME
## Values. `VALUE` holds a literal or a hole `<a/b>`; `EXPR` holds one expression as text.
VALUE, EXPR
OBJECT: `OBJECT ( ENTRY ( NAME k, <value> ) )` and `LIST ( <value>, … )`.
ENTRY, LIST
## Blocks
IF, TEST, THEN, ELSE, EACH
ITEMS: the second source of an EACH: a value the host or the view already has.
AS, ONE
AGENT: `ONE ( AGENT <did>, AS who )`, for `PATTERN /PROFILE(AGENT=…)`.
FRAGMENT: a group of nodes with no component of its own. As the root of a tree: a view for one kind of thing, drawn as a card on a level (`SIZE small`) or whole when one is in it (`SIZE large`). It has what a `VIEW` has.
SIZE, ANIMATE, SURFACE, PART, SUBJECT, SLOT_OUTLET
PANEL_OUTLET: where the panels of one lane are drawn.
DEFAULT: what a slot draws when no view was put in it.
ROUTES, ROUTE, PATH, ROUTE_OUTLET
## Local state
LOCAL, FIELD, TYPE, INITIAL, SYNC_PARAM, PERSIST
## Data. `ASK ( NAME n, OF <shape>, … )`: + OF, WITH, WHERE, WITHIN and WHEN stand in for a pattern
## until the engine matches Semtrex.
ASK, OF, WHERE, WITH, WITHIN, ORDER, LIMIT, WHEN
## `TEXT` in an ASK: only what has these words in one of its texts. `FROM` (below): how many to leave out first.
## Actions
ON, EVENT, DO, CALL, PROFILE, ARGS, ARG
SEND: Sends an operation to the source. + named by `OP` until `/CAN` gives the operation itself.
OP, FINALLY, SET_LOCAL, RESET_LOCAL, TOGGLE_LOCAL, TOGGLE_IN, CALL_LOCAL, TOUCH

## Functions in an expression

today, map, find, exists, all, filter, distinct, join, first, last, reverse, sum, min, max, sort, take, skip, concat, split, contains, startsWith, endsWith, trim, lower, upper, replace, round, floor, ceil, abs, pick, keys, values, plural, default, touched, valid, error, formValid, indexOf, without, slice, sortBy, put, merge, answered

Those over a list take it first: count(local.books). filter, map, find, exists and all can also stand after it with a name for each item: local.books.filter(b, b.title != "").
<!-- topic: views/class -->
# The class View

What add_model takes as shacl_json, a string with this JSON in it, with class_name "View". Use it as it is: the browser finds views by these addresses. A space that has a view has it already. Do not register it there again: a class is written whole, and a newer browser may have given it more properties.

```
{"target_class":"coasys://browser/View","interpretation_hint":"How things of one kind are drawn in the Coasys Browser: a tree as text. Never changed: a change is a new record with the same key and the next version. A record with draft true is only a proposal, which nobody sees until a person takes it.","properties":[{"path":"coasys://browser/type","name":"type","has_value":"coasys://browser/View","min_count":1,"max_count":1},{"path":"coasys://browser/view_name","name":"name","datatype":"http://www.w3.org/2001/XMLSchema#string","interpretation_hint":"What people call this view","max_count":1,"min_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_name","target":"value"}]},{"path":"coasys://browser/view_whatFor","name":"whatFor","datatype":"http://www.w3.org/2001/XMLSchema#string","interpretation_hint":"One sentence: what the view is for","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_whatFor","target":"value"}]},{"path":"coasys://browser/view_body","name":"body","datatype":"http://www.w3.org/2001/XMLSchema#string","interpretation_hint":"The whole text of the view, when it is not a file","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_body","target":"value"}]},{"path":"coasys://browser/view_file","name":"file","datatype":"http://www.w3.org/2001/XMLSchema#string","interpretation_hint":"The address of the file with the text","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_file","target":"value"}]},{"path":"coasys://browser/view_key","name":"key","datatype":"http://www.w3.org/2001/XMLSchema#string","interpretation_hint":"The same for all versions of one view","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_key","target":"value"}]},{"path":"coasys://browser/view_version","name":"version","datatype":"http://www.w3.org/2001/XMLSchema#decimal","interpretation_hint":"Its number among them, from 1","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_version","target":"value"}]},{"path":"coasys://browser/view_draft","name":"draft","datatype":"http://www.w3.org/2001/XMLSchema#boolean","interpretation_hint":"True for a proposal","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_draft","target":"value"}]},{"path":"coasys://browser/view_gone","name":"gone","datatype":"http://www.w3.org/2001/XMLSchema#boolean","interpretation_hint":"True when the view was taken away with this version","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_gone","target":"value"}]},{"path":"coasys://browser/view_madeWith","name":"madeWith","datatype":"http://www.w3.org/2001/XMLSchema#string","interpretation_hint":"The model that wrote it, when one did","max_count":1,"writable":true,"setter":[{"action":"setSingleTarget","source":"this","predicate":"coasys://browser/view_madeWith","target":"value"}]}],"constructor_actions":[{"action":"addLink","source":"this","predicate":"coasys://browser/type","target":"coasys://browser/View"}],"destructor_actions":[{"action":"removeLink","source":"this","predicate":"coasys://browser/type","target":"coasys://browser/View"}]}
```
<!-- topic: components -->
# Components of a view

Look one up before you use it, by its name: get_documentation(topic="components/we:button"). What each is, in a sentence, is on the page of its group: get_documentation(topic="components/show"). Place and look, which nearly all take: get_documentation(topic="components/look").

A property is PROP ( NAME variant, VALUE "soft" ), an event ON ( EVENT change, DO ( … ) ) with what it says in <event>: <event/detail> of a small part like we:input, <event> itself of one with a big first letter like we:Select. A child goes into a slot with SLOT start. A property that is not described is left out.

With USES ( PREFIX we, ADDRESS builtin:we ), each written like we:text:
- components/show (to show: words, pictures, sound and film): text, icon, icon-tile, animated-icon, image, avatar, badge, tag, blockquote, code, markdown, html, number, timestamp, typewriter, link, divider, shape, field, network-field, skeleton, progress-bar, alert, live-cursor, audio, video
- components/controls (to press, to write in, to choose): button, input, textarea, number-input, checkbox, radio, switch, slider, select, date-picker, color-picker, icon-picker, file-upload, form-field, pagination
- components/lists (lists, tables, trees, and what one can carry): menu (with menu-item, menu-group), tabs (with tab), table (with table-row, table-cell), tree (with tree-item), sortable, draggable, drop-zone, move-handle, resize-handle
- components/boxes (what holds others): Column, Row, Grid, Card, Canvas, Deck, CollapsedContent, FlipCard, scroll-area, tooltip, docked-drawer
- components/larger (larger ones, that do a whole job): AvatarStack, Search, Select, Combobox, DropdownMenu, Calendar, CodeEditor, AgentSteps, CountMark, SignalControl, BlockRenderer, BlockComposer, GraphView, ImageCrop

With USES ( PREFIX coasys, ADDRESS builtin:coasys ):
- coasys:TreeCanvas: The things of a place as cards, and the connections between them as trees. It keeps itself right.

With USES ( PREFIX html, ADDRESS builtin:html ), plain and without a look (get_documentation(topic="components/html")): button, div, span, p, a, ul, ol, li, section, header, footer, main, h1, h2, h3, h4, img, form, label, pre, code, strong, em.

Only for views that come with the browser: we:iframe, we:location-picker, we:popover, we:modal, we:drawer, we:EditableImage, we:ImageLightbox, we:AudioVisualiser, we:CaptureBar, we:CapturePad, we:ToastContainer, we:RecordForm, coasys:DnaMap, coasys:CallMedia, coasys:CallConnection.

(From coasys-browser 7dadf83f8. A browser of another version can have a few parts more or less; for one it does not have it draws a sentence.)
<!-- topic: components/show -->
# Components: to show: words, pictures, sound and film

With USES ( PREFIX we, ADDRESS builtin:we ). Each has a page: get_documentation(topic="components/we:button").

- we:text: Words, in one of the sizes of the theme.
- we:icon: A drawing from the set of Phosphor, by its name.
- we:icon-tile: An icon on a small coloured tile.
- we:animated-icon: A small drawing that moves, for something that happens now.
- we:image: A picture from an address.
- we:avatar: The face of somebody: a picture, letters, or a pattern from an id.
- we:badge: A word or a number on a small ground, for a state.
- we:tag: A word one can take away again.
- we:blockquote: What somebody else said.
- we:code: Words of a machine, in a line or as a block.
- we:markdown: Text with the signs of Markdown, drawn.
- we:html: A piece of HTML, cleaned of all that could run.
- we:number: A number, whole or shortened.
- we:timestamp: A time, as a date or as how long ago, that keeps itself right.
- we:typewriter: A line whose end types itself, one phrase after the other.
- we:link: Words that lead to an address.
- we:divider: A line between two things.
- we:shape: A drawing made of paths, circles and rectangles.
- we:field: A quiet drawing behind something: lines in the colour of the theme.
- we:network-field: A quiet net of points and lines behind something.
- we:skeleton: A grey place for what has not come yet.
- we:progress-bar: How much of something is done.
- we:alert: A sentence that has to be seen.
- we:live-cursor: The pointer of somebody else, with the name.
- we:audio: A player for a sound.
- we:video: A player for a film.
<!-- topic: components/controls -->
# Components: to press, to write in, to choose

With USES ( PREFIX we, ADDRESS builtin:we ). Each has a page: get_documentation(topic="components/we:button").

- we:button: Something to press.
- we:input: One line to write in.
- we:textarea: Several lines to write in.
- we:number-input: A number to write, or to count up and down.
- we:checkbox: Yes or no, one of several that go together.
- we:radio: One of several, and only one.
- we:switch: On or off, at once.
- we:slider: A number on a line between two ends.
- we:select: One of a list that opens.
- we:date-picker: A day out of a calendar, and a time with it.
- we:color-picker: A colour, from the theme or by hand.
- we:icon-picker: An icon out of all there are.
- we:file-upload: A place to drop files, or to look for them.
- we:form-field: A name, a sentence and what is wrong, around something to fill in.
- we:pagination: The pages of something long.
<!-- topic: components/lists -->
# Components: lists, tables, trees, and what one can carry

With USES ( PREFIX we, ADDRESS builtin:we ). Each has a page: get_documentation(topic="components/we:button").

- we:menu (with menu-item, menu-group): A list of things to do.
- we:tabs (with tab): Several pages in one place, and which one is open.
- we:table (with table-row, table-cell): Rows and columns.
- we:tree (with tree-item): Things that have others under them.
- we:sortable: Things one can take and put in another order.
- we:draggable: Something one can take and carry elsewhere.
- we:drop-zone: A place where something that is carried can be put down.
- we:move-handle: Something to take hold of, that says how far it was moved.
- we:resize-handle: An edge to take hold of, that says how far it was pulled.
<!-- topic: components/boxes -->
# Components: what holds others

With USES ( PREFIX we, ADDRESS builtin:we ). Each has a page: get_documentation(topic="components/we:button").

- we:Column: Things one under the other.
- we:Row: Things beside each other.
- we:Grid: Things in columns, as many as there is room for.
- we:Card: A ground with an edge around things that go together.
- we:Canvas: A sheet of a size of its own, on which each thing has its place. The sheet grows and shrinks with the room.
- we:Deck: Several things side by side, or one after the other.
- we:CollapsedContent: Something long, of which one sees the beginning.
- we:FlipCard: A card with a front and a back, that turns when it is pressed.
- we:scroll-area: A box one can scroll in.
- we:tooltip: A word that comes when the pointer rests on something.
- we:docked-drawer: A sheet at the edge of its own box, over it or beside it.
<!-- topic: components/larger -->
# Components: larger ones, that do a whole job

With USES ( PREFIX we, ADDRESS builtin:we ). Each has a page: get_documentation(topic="components/we:button").

- we:AvatarStack: Several faces, one half behind the other.
- we:Search: One line to look for something.
- we:Select: One of a list that opens, with its name in front.
- we:Combobox: One of a list, found by writing.
- we:DropdownMenu: A button with a menu behind it.
- we:Calendar: A month, with the days on which something is.
- we:CodeEditor: A text of JSON or CSS to read or write, with its colours.
- we:AgentSteps: What an agent did, step by step.
- we:CountMark: A sign with a number, for how many like something.
- we:SignalControl: A way to say what one thinks of something: a sign, a rating or a line.
- we:BlockRenderer: What somebody wrote with the editor of WE, to read.
- we:BlockComposer: The editor of WE: text, lists, pictures and more, block by block.
- we:GraphView: Points and the lines between them. Here it draws those it is given (`static`), and the canvas of a template.
- we:ImageCrop: A picture to cut, turn and flip.
<!-- topic: components/look -->
# Place and look

Nearly every part of we takes these. gap, p, px, py, m and r take "100" to "700": 200 is small, 400 normal, 600 wide. width and height are CSS lengths. color is text, text-muted, accent-text, success-text, warning-text or danger-text; bg is page, surface, surface-sunken or surface-raised.

- tone: neutral | accent | success | warning | danger | red | orange | yellow | lime | green | teal | cyan | blue | purple | pink
- bg, bgImage, bgPosition, bgImageTint, color, border, borderColor, borderTop, borderRight, borderBottom, borderLeft, borderWidth, ring, transform, filter, clip, transformOrigin, backdropFilter, transition, fontStretch, fontVariantNumeric, cursor, width, height, minWidth, minHeight, maxWidth, aspectRatio, maxHeight, gap, rowGap, columnGap, gridRows, gridColumn, gridRow, gridArea, scrollSnap, alignSelf, top, right, bottom, left, p, pl, pr, pt, pb, px, py, r, rt, rb, rl, rr, rtl, rtr, rbr, rbl: string
- bgFit: cover | contain
- bgImageOpacity, lineClamp: number
- opacity: 50 | 100 | 200 | 300 | 400 | 500 | 600 | 700 | 800 | 900 | 150 | 250 | 350 | 450 | 550 | 650 | 750 | 850 | 950 (or another number or string)
- shadow: xs | sm | md | lg | xl | xxl | left | right | top | bottom | glow (or another string)
- x, y, rotate, scale, gridColumns, flex, flexShrink, zoom: string or number
- blend: normal | multiply | screen | overlay | darken | lighten | color-dodge | color-burn | hard-light | soft-light | difference | exclusion | hue | saturation | color | luminosity
- textAlign: left | right | start | end | center | justify
- fontFamily: base | mozilla | boldonse | mono | heading (or another string)
- fontWeight: 100 | 200 | 300 | 400 | 500 | 600 | 700 | 800 | 900 | normal | regular | medium | semibold | bold | light | bolder
- fontSize: 50 | 100 | 200 | 300 | 400 | 500 | 600 | 700 | 800 | 900 | 1000 | 150 | 250 | 350 | 450 | 550 | 650 | 750 | 850 | 950 | base (or another string)
- lineHeight: normal | none | tight | snug | relaxed | loose | font (or another string)
- letterSpacing: normal | tight | tighter | wide | wider | widest (or another string)
- textDecoration: none | underline | line-through | overline
- textTransform: none | uppercase | lowercase | capitalize
- whiteSpace: normal | nowrap | pre | pre-wrap | pre-line | break-spaces
- overflowWrap: normal | break-word | anywhere
- fontStyle: normal | italic | oblique
- textOverflow: clip | ellipsis
- userSelect: none | auto | text | all
- pointerEvents: none | auto
- visibility: hidden | visible | collapse
- containerUnits, wrap, hoverGroup, current: boolean
- display: none | block | inline | inline-block | flex | inline-flex | grid | inline-grid | flow-root | contents | table | table-row | table-cell | list-item
- direction: row | row-reverse | column | column-reverse
- ax, ay: start | end | center | between | around | even | stretch | baseline
- gridAreas: string or list
- scrollSnapAlign: start | end | center | none
- verticalAlign: top | bottom | baseline | middle | text-top | text-bottom
- overflow, overflowX, overflowY: overlay | clip | auto | hidden | visible | scroll
- scrollbarWidth: none | auto | thin
- scrollbarGutter: auto | stable | stable both-edges
- zIndex: number or string
- position: sticky | static | relative | absolute
- m, ml, mr, mt, mb, mx, my: 0 | 50 | 100 | 200 | 300 | 400 | 500 | 600 | 700 | 800 | 900 | 1000 | 150 | 250 | 350 | 450 | 550 | 650 | 750 | 850 | 950 (or another string)
- styles, hoverProps, activeProps, focusProps, disabledProps, groupHoverProps, currentProps, smUpProps, mdUpProps, lgUpProps: object

A view stays in its own frame: position is never fixed, and zIndex is a number up to 10.
<!-- topic: components/html -->
# HTML elements

- html:button: Something to press, without a look.
- html:div: A box.
- html:span: A piece of a line.
- html:p: A paragraph.
- html:a: Words that lead to an address.
- html:ul: A list with dots.
- html:ol: A list with numbers.
- html:li: One thing in a list.
- html:section: A part of a page.
- html:header: The head of a page or of a part.
- html:footer: The foot of a page or of a part.
- html:main: What a page is about.
- html:h1: The heading of a page.
- html:h2: The heading of a part.
- html:h3: A smaller heading.
- html:h4: The smallest heading.
- html:img: A picture from an address.
- html:form: Things that are filled in together.
- html:label: The name of something to fill in.
- html:pre: Text with its spaces and lines as they are.
- html:code: Words of a machine.
- html:strong: Words with weight.
- html:em: Words said in another voice.

They take href, target, rel, download, src, srcset, sizes, alt, width, height, loading, title, role, tabindex, dir, lang, hidden, for, start, reversed, value, style, styles, and names with data- or aria-. No class and no id. styles is an OBJECT of CSS properties, for one element.

Example:
```
html:a ( PROP ( NAME href, VALUE "https://example.org" ), TEXT "A page" )
```
<!-- topic: components/we:text -->
# we:text

Words, in one of the sizes of the theme.

Properties:
- text: string
- variant: overline | display | heading-sm | heading-md | heading-lg | heading-xl | subheading | ingress | body | label | footnote | eyebrow | caption | title | code
- tag: p | label | h1 | h2 | h3 | h4 | h5 | h6 | small | b | i | span | div
- inline: boolean
- uppercase: boolean
- italic: boolean
- truncate: boolean
- lines: number
- gradient: string
- shine: boolean
- loading: boolean
- loadingWidth: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Column ( PROP ( NAME "gap", VALUE "200" ), we:text ( PROP ( NAME "variant", VALUE "heading-md" ), TEXT "A heading" ), we:text ( TEXT "Words as they are read." ), we:text ( PROP ( NAME "variant", VALUE "footnote" ), PROP ( NAME "color", VALUE "text-muted" ), TEXT "A note under them" ) )
```
<!-- topic: components/we:icon -->
# we:icon

A drawing from the set of Phosphor, by its name.

Properties:
- name: string
- color: string
- size: string
- weight: regular | bold | light | thin | fill | duotone
- gradient: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:icon ( PROP ( NAME "name", VALUE "leaf" ) ), we:icon ( PROP ( NAME "name", VALUE "heart" ), PROP ( NAME "weight", VALUE "fill" ), PROP ( NAME "color", VALUE "danger-text" ) ), we:icon ( PROP ( NAME "name", VALUE "house" ), PROP ( NAME "size", VALUE "lg" ) ) )
```
<!-- topic: components/we:icon-tile -->
# we:icon-tile

An icon on a small coloured tile.

Properties:
- name: string
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:icon-tile ( PROP ( NAME "name", VALUE "leaf" ), PROP ( NAME "tone", VALUE "success" ) ) )
```
<!-- topic: components/we:animated-icon -->
# we:animated-icon

A small drawing that moves, for something that happens now.

Properties:
- name: spinner | live | typing | speaking
- size: string
- color: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:animated-icon ( PROP ( NAME "name", VALUE "spinner" ) ), we:animated-icon ( PROP ( NAME "name", VALUE "live" ) ), we:animated-icon ( PROP ( NAME "name", VALUE "typing" ) ) )
```
<!-- topic: components/we:image -->
# we:image

A picture from an address.

Properties:
- src: string or object
- alt: string
- fit: cover | contain | none | fill | scale-down
- loading: eager | lazy
- gradient: string
- objectPosition: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:image ( PROP ( NAME "src", VALUE "https://example.org/picture.jpg" ), PROP ( NAME "alt", VALUE "A hill" ), PROP ( NAME "width", VALUE "200px" ), PROP ( NAME "aspectRatio", VALUE "16/10" ), PROP ( NAME "r", VALUE "300" ) )
```
<!-- topic: components/we:avatar -->
# we:avatar

The face of somebody: a picture, letters, or a pattern from an id.

Properties:
- image: string
- hash: string
- initials: string
- icon: string
- size: string
- clickable: boolean
- ringColor: string
- ringWidth: string
- edgeColor: string
- edgeWidth: string
- shape: tile | circle
- fill: vivid
- hue: number

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:avatar ( PROP ( NAME "initials", VALUE "MK" ), PROP ( NAME "hash", VALUE "did:1" ) ), we:avatar ( PROP ( NAME "hash", VALUE "did:2" ) ), we:avatar ( PROP ( NAME "image", VALUE "https://example.org/picture.jpg" ) ) )
```
<!-- topic: components/we:badge -->
# we:badge

A word or a number on a small ground, for a state.

Properties:
- variant: soft | solid
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:badge ( TEXT "new" ), we:badge ( PROP ( NAME "tone", VALUE "success" ), TEXT "done" ), we:badge ( PROP ( NAME "variant", VALUE "solid" ), PROP ( NAME "tone", VALUE "danger" ), TEXT "3" ) )
```
<!-- topic: components/we:tag -->
# we:tag

A word one can take away again.

Properties:
- variant: soft | solid
- size: xs | sm | md | lg | xl
- dismissible: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, close.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:tag ( PROP ( NAME "dismissible", VALUE true ), TEXT "garden" ) )
```
<!-- topic: components/we:blockquote -->
# we:blockquote

What somebody else said.

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:blockquote ( TEXT "We meet at seven." )
```
<!-- topic: components/we:code -->
# we:code

Words of a machine, in a line or as a block.

Properties:
- block: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:code ( PROP ( NAME "block", VALUE true ), TEXT "git status" )
```
<!-- topic: components/we:markdown -->
# we:markdown

Text with the signs of Markdown, drawn.

Properties:
- content: string
- markdownGap: string
- headings: document

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:markdown ( PROP ( NAME "content", VALUE "**Bring** a ladder, and\n\n- a rope\n- two hands" ) )
```
<!-- topic: components/we:html -->
# we:html

A piece of HTML, cleaned of all that could run.

Properties:
- content: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:html ( PROP ( NAME "content", VALUE "<p>With <strong>weight</strong> and a <a href=\"https://coasys.org\">link</a>.</p>" ) )
```
<!-- topic: components/we:number -->
# we:number

A number, whole or shortened.

Properties:
- value: number
- shorten: boolean
- precision: number
- locale: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:number ( PROP ( NAME "value", VALUE 1204 ) ), we:number ( PROP ( NAME "value", VALUE 1500000 ), PROP ( NAME "shorten", VALUE true ) ) )
```
<!-- topic: components/we:timestamp -->
# we:timestamp

A time, as a date or as how long ago, that keeps itself right.

Properties:
- value: string
- relative: boolean
- relativeStyle: long | short | narrow
- locale: string
- glance: boolean
- dayLabel: boolean
- elapsed: boolean
- clock: boolean
- nearDay: boolean
- dateStyle: medium | full | long | short
- timeStyle: medium | full | long | short
- weekday: long | short | narrow
- year: numeric | 2-digit
- month: long | short | narrow | numeric | 2-digit
- day: numeric | 2-digit
- hour: numeric | 2-digit
- minute: numeric | 2-digit
- second: numeric | 2-digit
- timeZone: string
- hourCycle: h11 | h12 | h23 | h24

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:timestamp ( PROP ( NAME "value", VALUE "2026-12-01T18:00:00Z" ) ), we:timestamp ( PROP ( NAME "value", VALUE "2026-12-01T18:00:00Z" ), PROP ( NAME "relative", VALUE true ) ) )
```
<!-- topic: components/we:typewriter -->
# we:typewriter

A line whose end types itself, one phrase after the other.

Properties:
- text: string
- phrases: list
- phraseColor: string
- typeMs: number
- deleteMs: number
- holdMs: number

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:typewriter ( PROP ( NAME "text", VALUE "We are building" ), PROP ( NAME "phrases", LIST ( VALUE "a garden", VALUE "a hall" ) ) )
```
<!-- topic: components/we:link -->
# we:link

Words that lead to an address.

Properties:
- href: string
- target: string
- rel: string
- download: string
- label: string
- disabled: boolean
- variant: string
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:link ( PROP ( NAME "href", VALUE "https://coasys.org" ), PROP ( NAME "target", VALUE "_blank" ), TEXT "coasys.org" )
```
<!-- topic: components/we:divider -->
# we:divider

A line between two things.

Properties:
- orientation: horizontal | vertical
- variant: solid | dashed | dotted | double
- color: string
- thickness: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:divider
```
<!-- topic: components/we:shape -->
# we:shape

A drawing made of paths, circles and rectangles.

Properties:
- viewBox: string
- marks: list
- fit: cover | contain | stretch
- label: string
- size: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:shape ( PROP ( NAME "viewBox", VALUE "0 0 100 100" ), PROP ( NAME "width", VALUE "56px" ), PROP ( NAME "height", VALUE "56px" ), PROP ( NAME "color", VALUE "accent-text" ), PROP ( NAME "label", VALUE "A sun" ), PROP ( NAME "marks", LIST ( OBJECT ( ENTRY ( NAME "cx", VALUE 50 ), ENTRY ( NAME "cy", VALUE 50 ), ENTRY ( NAME "r", VALUE 24 ), ENTRY ( NAME "fill", VALUE "currentColor" ) ), OBJECT ( ENTRY ( NAME "d", VALUE "M50 4 V18 M50 82 V96 M4 50 H18 M82 50 H96" ), ENTRY ( NAME "stroke", VALUE "currentColor" ), ENTRY ( NAME "strokeWidth", VALUE 6 ) ) ) ) )
```
<!-- topic: components/we:field -->
# we:field

A quiet drawing behind something: lines in the colour of the theme.

Properties:
- pattern: network | mend | play | filings | cycles
- seed: number
- interactive: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "position", VALUE "relative" ), PROP ( NAME "height", VALUE "110px" ), PROP ( NAME "width", VALUE "100%" ), PROP ( NAME "overflow", VALUE "hidden" ), we:field ( PROP ( NAME "pattern", VALUE "network" ), PROP ( NAME "height", VALUE "100%" ), PROP ( NAME "width", VALUE "100%" ) ) )
```
<!-- topic: components/we:network-field -->
# we:network-field

A quiet net of points and lines behind something.

Properties:
- pulse: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "position", VALUE "relative" ), PROP ( NAME "height", VALUE "110px" ), PROP ( NAME "width", VALUE "100%" ), PROP ( NAME "overflow", VALUE "hidden" ), we:network-field ( PROP ( NAME "height", VALUE "100%" ), PROP ( NAME "width", VALUE "100%" ) ) )
```
<!-- topic: components/we:skeleton -->
# we:skeleton

A grey place for what has not come yet.

Properties:
- width: string
- height: string
- animation: pulse | wave

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:skeleton ( PROP ( NAME "width", VALUE "220px" ), PROP ( NAME "height", VALUE "20px" ) )
```
<!-- topic: components/we:progress-bar -->
# we:progress-bar

How much of something is done.

Properties:
- value: number
- max: number
- size: xs | sm | md | lg | xl
- label: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:progress-bar ( PROP ( NAME "value", VALUE 40 ), PROP ( NAME "max", VALUE 100 ), PROP ( NAME "label", VALUE "Done" ) )
```
<!-- topic: components/we:alert -->
# we:alert

A sentence that has to be seen.

Properties:
- variant: soft | edge
- dismissible: boolean
- icon: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, close.

Example:
```
we:alert ( PROP ( NAME "tone", VALUE "warning" ), PROP ( NAME "icon", VALUE "warning" ), TEXT "The hall is closed on Monday." )
```
<!-- topic: components/we:live-cursor -->
# we:live-cursor

The pointer of somebody else, with the name.

Properties:
- name: string
- hash: string
- image: string
- color: string
- badge: boolean
- speaking: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "position", VALUE "relative" ), PROP ( NAME "height", VALUE "48px" ), PROP ( NAME "width", VALUE "100%" ), PROP ( NAME "overflow", VALUE "hidden" ), we:live-cursor ( PROP ( NAME "name", VALUE "Maya" ), PROP ( NAME "hash", VALUE "did:1" ) ) )
```
<!-- topic: components/we:audio -->
# we:audio

A player for a sound.

Properties:
- src: string
- controls: boolean
- preload: none | auto | metadata
- autoplay: boolean
- loop: boolean
- muted: boolean
- stream: object

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:audio ( PROP ( NAME "src", VALUE "https://example.org/sound.mp3" ), PROP ( NAME "controls", VALUE true ) )
```
<!-- topic: components/we:video -->
# we:video

A player for a film.

Properties:
- src: string
- poster: string
- controls: boolean
- preload: none | auto | metadata
- fit: cover | contain | none | fill | scale-down
- autoplay: boolean
- loop: boolean
- muted: boolean
- playsinline: boolean
- tracks: list
- crossorigin: anonymous | use-credentials
- stream: object

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:video ( PROP ( NAME "poster", VALUE "https://example.org/picture.jpg" ), PROP ( NAME "controls", VALUE true ), PROP ( NAME "width", VALUE "240px" ), PROP ( NAME "height", VALUE "150px" ), PROP ( NAME "fit", VALUE "cover" ) )
```
<!-- topic: components/we:iframe -->
# we:iframe

The page of somebody else in a frame: a film of YouTube or Vimeo. The policy of the page lets in no others.

Only the views that come with the browser may use it. It loads a page of somebody else. In a view of a space a sentence stands in its place.
<!-- topic: components/we:button -->
# we:button

Something to press.

Properties:
- variant: soft | solid | outline | ghost | bare | scrim
- size: xs | sm | md | lg | xl
- text: string
- label: string
- expanded: boolean
- pressed: boolean
- href: string
- disabled: boolean
- loading: boolean
- gradient: boolean
- square: boolean
- autofocus: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click. Slots: start, end.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:button ( PROP ( NAME "variant", VALUE "solid" ), TEXT "Do it" ), we:button ( PROP ( NAME "variant", VALUE "soft" ), TEXT "Later" ), we:button ( PROP ( NAME "variant", VALUE "ghost" ), PROP ( NAME "square", VALUE true ), PROP ( NAME "label", VALUE "More" ), we:icon ( PROP ( NAME "name", VALUE "dots-three" ) ) ) )
```
<!-- topic: components/we:input -->
# we:input

One line to write in.

Properties:
- value: string
- max: string
- min: string
- maxlength: number
- minlength: number
- pattern: string
- name: string
- label: string
- invalid: boolean
- hint: string
- step: string
- placeholder: string
- autocomplete: string
- autofocus: boolean
- disabled: boolean
- required: boolean
- readonly: boolean
- type: string
- revealable: boolean
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, input, change, focus, blur, keydown. Slots: start, end.

Example:
```
we:input ( PROP ( NAME "placeholder", VALUE "Name" ), PROP ( NAME "label", VALUE "Name" ), we:icon ( PROP ( NAME "name", VALUE "user" ), SLOT start ) )
```
<!-- topic: components/we:textarea -->
# we:textarea

Several lines to write in.

Properties:
- value: string
- name: string
- label: string
- placeholder: string
- rows: number
- maxlength: number
- minlength: number
- disabled: boolean
- invalid: boolean
- required: boolean
- readonly: boolean
- resize: none | horizontal | vertical | both
- autoGrow: boolean
- maxRows: number
- submitOnEnter: boolean
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, input, change, focus, blur, submit. Slots: start, end.

Example:
```
we:textarea ( PROP ( NAME "placeholder", VALUE "What happened?" ), PROP ( NAME "label", VALUE "What happened" ), PROP ( NAME "rows", VALUE 3 ), PROP ( NAME "autoGrow", VALUE true ) )
```
<!-- topic: components/we:number-input -->
# we:number-input

A number to write, or to count up and down.

Properties:
- value: number
- min: number
- max: number
- step: number
- disabled: boolean
- invalid: boolean
- name: string
- label: string
- placeholder: string
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:number-input ( PROP ( NAME "value", VALUE 3 ), PROP ( NAME "min", VALUE 0 ), PROP ( NAME "max", VALUE 10 ), PROP ( NAME "label", VALUE "How many" ) )
```
<!-- topic: components/we:checkbox -->
# we:checkbox

Yes or no, one of several that go together.

Properties:
- checked: boolean
- disabled: boolean
- name: string
- label: string
- value: string
- size: xs | sm | md | lg | xl
- variant: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:checkbox ( PROP ( NAME "checked", VALUE true ), TEXT "I bring something" )
```
<!-- topic: components/we:radio -->
# we:radio

One of several, and only one.

Properties:
- checked: boolean
- disabled: boolean
- name: string
- label: string
- value: string
- size: xs | sm | md | lg | xl
- variant: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:radio ( PROP ( NAME "name", VALUE "day" ), PROP ( NAME "value", VALUE "mo" ), PROP ( NAME "checked", VALUE true ), TEXT "Monday" ), we:radio ( PROP ( NAME "name", VALUE "day" ), PROP ( NAME "value", VALUE "tu" ), TEXT "Tuesday" ) )
```
<!-- topic: components/we:switch -->
# we:switch

On or off, at once.

Properties:
- checked: boolean
- disabled: boolean
- name: string
- label: string
- value: string
- size: xs | sm | md | lg | xl
- variant: string
- labelOff: string
- labelOn: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "300" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:switch ( PROP ( NAME "checked", VALUE true ), PROP ( NAME "label", VALUE "Tell me" ) ), we:text ( TEXT "Tell me" ) )
```
<!-- topic: components/we:slider -->
# we:slider

A number on a line between two ends.

Properties:
- value: number
- min: number
- max: number
- step: number
- disabled: boolean
- name: string
- label: string
- size: xs | sm | md | lg | xl
- showValue: boolean
- ticks: auto | on | off
- marks: list
- valueText: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, input, change.

Example:
```
we:slider ( PROP ( NAME "value", VALUE 40 ), PROP ( NAME "min", VALUE 0 ), PROP ( NAME "max", VALUE 100 ), PROP ( NAME "label", VALUE "How sure" ), PROP ( NAME "showValue", VALUE true ) )
```
<!-- topic: components/we:select -->
# we:select

One of a list that opens.

Properties:
- options: list
- value: string
- placeholder: string
- disabled: boolean
- invalid: boolean
- searchable: boolean
- fit: boolean
- variant: token
- name: string
- label: string
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:select ( PROP ( NAME "options", LIST ( OBJECT ( ENTRY ( NAME "label", VALUE "Apple" ), ENTRY ( NAME "value", VALUE "apple" ) ), OBJECT ( ENTRY ( NAME "label", VALUE "Pear" ), ENTRY ( NAME "value", VALUE "pear" ) ), OBJECT ( ENTRY ( NAME "label", VALUE "Plum" ), ENTRY ( NAME "value", VALUE "plum" ) ) ) ), PROP ( NAME "value", VALUE "pear" ), PROP ( NAME "label", VALUE "Fruit" ) )
```
<!-- topic: components/we:date-picker -->
# we:date-picker

A day out of a calendar, and a time with it.

Properties:
- value: string
- showTime: boolean
- placeholder: string
- disabled: boolean
- name: string
- label: string
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:date-picker ( PROP ( NAME "value", VALUE "2026-12-31" ), PROP ( NAME "label", VALUE "When" ) )
```
<!-- topic: components/we:color-picker -->
# we:color-picker

A colour, from the theme or by hand.

Properties:
- value: string
- disabled: boolean
- name: string
- palette: list
- tokens: boolean
- alpha: boolean
- clearable: boolean
- confirm: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change, preview.

Example:
```
we:color-picker ( PROP ( NAME "value", VALUE "#3b6ea5" ) )
```
<!-- topic: components/we:icon-picker -->
# we:icon-picker

An icon out of all there are.

Properties:
- value: string
- disabled: boolean
- name: string
- label: string
- size: xs | sm | md | lg | xl
- placeholder: string
- compact: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:icon-picker ( PROP ( NAME "value", VALUE "leaf" ), PROP ( NAME "label", VALUE "Icon" ) )
```
<!-- topic: components/we:location-picker -->
# we:location-picker

A place on the map of the world.

Only the views that come with the browser may use it. It asks a server for the map and tells it which place was pressed. In a view of a space a sentence stands in its place.
<!-- topic: components/we:file-upload -->
# we:file-upload

A place to drop files, or to look for them.

Properties:
- accept: string
- multiple: boolean
- disabled: boolean
- name: string
- raw: boolean
- forget: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:file-upload ( PROP ( NAME "accept", VALUE "image/*" ) )
```
<!-- topic: components/we:form-field -->
# we:form-field

A name, a sentence and what is wrong, around something to fill in.

Properties:
- label: string
- description: string
- error: string
- required: boolean
- reserveError: boolean
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:form-field ( PROP ( NAME "label", VALUE "Title" ), PROP ( NAME "description", VALUE "What people see first" ), we:input ( PROP ( NAME "placeholder", VALUE "Title" ) ) )
```
<!-- topic: components/we:pagination -->
# we:pagination

The pages of something long.

Properties:
- page: number
- total: number
- siblings: number
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:pagination ( PROP ( NAME "page", VALUE 2 ), PROP ( NAME "total", VALUE 9 ) )
```
<!-- topic: components/we:menu components/we:menu-item components/we:menu-group -->
# we:menu

A list of things to do.

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:menu ( PROP ( NAME "width", VALUE "220px" ), we:menu-item ( we:icon ( PROP ( NAME "name", VALUE "pencil" ), SLOT start ), TEXT "Edit" ), we:menu-item ( PROP ( NAME "tone", VALUE "danger" ), TEXT "Delete" ) )
```

# we:menu-item

One thing to do in a menu.

Needs: The part menu around it.

Properties:
- selected: boolean
- size: xs | sm | md | lg | xl
- active: boolean
- disabled: boolean
- dismiss: boolean
- label: string
- value: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, select. Slots: start, end.

Example:
```
we:menu ( PROP ( NAME "width", VALUE "220px" ), we:menu-item ( PROP ( NAME "selected", VALUE true ), TEXT "By name" ) )
```

# we:menu-group

Several things of a menu under one heading, that can be folded.

Needs: The part menu around it.

Properties:
- collapsible: boolean
- open: boolean
- heading: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click. Slots: start, end.

Example:
```
we:menu ( PROP ( NAME "width", VALUE "220px" ), we:menu-group ( PROP ( NAME "open", VALUE true ), PROP ( NAME "collapsible", VALUE true ), we:text ( PROP ( NAME "variant", VALUE "overline" ), SLOT start, TEXT "Sort" ), we:menu-item ( TEXT "By name" ), we:menu-item ( TEXT "By time" ) ) )
```
<!-- topic: components/we:tabs components/we:tab -->
# we:tabs

Several pages in one place, and which one is open.

Properties:
- selectedKey: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:tabs ( PROP ( NAME "selectedKey", VALUE "a" ), we:tab ( PROP ( NAME "key", VALUE "a" ), PROP ( NAME "label", VALUE "Plan" ) ), we:tab ( PROP ( NAME "key", VALUE "b" ), PROP ( NAME "label", VALUE "People" ) ) )
```

# we:tab

The name of one page in tabs.

Needs: The part tabs around it.

Properties:
- key: string
- selected: boolean
- size: xs | sm | md | lg | xl
- disabled: boolean
- label: string
- selectedProps: object

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:tabs ( PROP ( NAME "selectedKey", VALUE "b" ), we:tab ( PROP ( NAME "key", VALUE "b" ), PROP ( NAME "label", VALUE "People" ) ) )
```
<!-- topic: components/we:table components/we:table-row components/we:table-cell -->
# we:table

Rows and columns.

Properties:
- label: string
- columns: string or list
- fixed: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:table ( PROP ( NAME "label", VALUE "Loans" ), PROP ( NAME "columns", LIST ( VALUE "140px", VALUE "80px" ) ), we:table-row ( PROP ( NAME "variant", VALUE "header" ), we:table-cell ( TEXT "Thing" ), we:table-cell ( PROP ( NAME "numeric", VALUE true ), TEXT "Days" ) ), we:table-row ( we:table-cell ( TEXT "Ladder" ), we:table-cell ( PROP ( NAME "numeric", VALUE true ), TEXT "4" ) ) )
```

# we:table-row

One row of a table.

Needs: The part table around it.

Properties:
- variant: header
- selected: boolean
- checked: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:table ( PROP ( NAME "label", VALUE "One row" ), we:table-row ( PROP ( NAME "selected", VALUE true ), we:table-cell ( TEXT "Drill" ), we:table-cell ( TEXT "at Joe" ) ) )
```

# we:table-cell

One field in a row of a table.

Needs: The part table-row around it.

Properties:
- numeric: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:table ( PROP ( NAME "label", VALUE "One field" ), we:table-row ( we:table-cell ( TEXT "Saw" ) ) )
```
<!-- topic: components/we:tree components/we:tree-item -->
# we:tree

Things that have others under them.

Properties:
- selected: string
- label: string
- caret: start | end
- lead: string
- presence: list

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, selectedchange.

Example:
```
we:tree ( PROP ( NAME "label", VALUE "Plan" ), we:tree-item ( PROP ( NAME "value", VALUE "a" ), PROP ( NAME "label", VALUE "Hall" ), PROP ( NAME "open", VALUE true ), PROP ( NAME "expandable", VALUE true ), we:tree-item ( PROP ( NAME "value", VALUE "b" ), PROP ( NAME "label", VALUE "Roof" ), SLOT children, TEXT "Roof" ), TEXT "Hall" ) )
```

# we:tree-item

One row of a tree, and those under it.

Needs: The part tree around it.

Properties:
- value: string
- label: string
- open: boolean
- expandable: boolean
- heading: boolean
- selected: boolean
- pressed: boolean
- tabStop: boolean
- level: number
- scope: boolean
- faces: list
- facesUnder: list
- caretAt: start | end

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, openchange. Slots: children.

Example:
```
we:tree ( PROP ( NAME "label", VALUE "One row" ), we:tree-item ( PROP ( NAME "value", VALUE "a" ), PROP ( NAME "label", VALUE "Garden" ), TEXT "Garden" ) )
```
<!-- topic: components/we:sortable -->
# we:sortable

Things one can take and put in another order.

Properties:
- direction: horizontal | vertical
- gap: string
- zone: string
- group: string
- locked: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, moved, reorder.

Example:
```
we:sortable ( PROP ( NAME "direction", VALUE "horizontal" ), PROP ( NAME "gap", VALUE "200" ), PROP ( NAME "zone", VALUE "example" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), PROP ( NAME "data-id", VALUE "a" ), we:text ( TEXT "First" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), PROP ( NAME "data-id", VALUE "b" ), we:text ( TEXT "Second" ) ) )
```
<!-- topic: components/we:draggable -->
# we:draggable

Something one can take and carry elsewhere.

Properties:
- entity: string
- recordId: string
- datasetKey: string
- label: string
- icon: string
- preview: object
- origin: object
- within: object
- effect: copy | move | link
- disabled: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:draggable ( PROP ( NAME "entity", VALUE "Example" ), PROP ( NAME "recordId", VALUE "a" ), PROP ( NAME "label", VALUE "Ladder" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Take me" ) ) )
```
<!-- topic: components/we:drop-zone -->
# we:drop-zone

A place where something that is carried can be put down.

Properties:
- accepts: string
- disabled: boolean
- noArm: boolean
- noSelf: boolean
- hint: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, dropped, dropenter.

Example:
```
we:drop-zone ( PROP ( NAME "accepts", VALUE "Example" ), PROP ( NAME "hint", VALUE "Put it here" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Put it here" ) ) )
```
<!-- topic: components/we:move-handle -->
# we:move-handle

Something to take hold of, that says how far it was moved.

Properties:
- step: number
- dragging: boolean
- label: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:move-handle ( PROP ( NAME "label", VALUE "Move" ), PROP ( NAME "width", VALUE "40px" ), PROP ( NAME "height", VALUE "24px" ), we:icon ( PROP ( NAME "name", VALUE "dots-six" ) ) )
```
<!-- topic: components/we:resize-handle -->
# we:resize-handle

An edge to take hold of, that says how far it was pulled.

Properties:
- orientation: horizontal | vertical
- align: start | end | center
- line: none | auto
- step: number
- dragging: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, resizestart, resize, resizeend.

Example:
```
we:Row ( PROP ( NAME "height", VALUE "48px" ), PROP ( NAME "width", VALUE "120px" ), PROP ( NAME "position", VALUE "relative" ), PROP ( NAME "bg", VALUE "surface-sunken" ), we:resize-handle ( PROP ( NAME "orientation", VALUE "vertical" ) ) )
```
<!-- topic: components/we:Column -->
# we:Column

Things one under the other.

Properties:
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Column ( PROP ( NAME "gap", VALUE "200" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "One" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Two" ) ) )
```
<!-- topic: components/we:Row -->
# we:Row

Things beside each other.

Properties:
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "gap", VALUE "200" ), PROP ( NAME "ay", VALUE "center" ), PROP ( NAME "wrap", VALUE true ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "One" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Two" ) ) )
```
<!-- topic: components/we:Grid -->
# we:Grid

Things in columns, as many as there is room for.

Properties:
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)
- template: string
- columns: number
- minChildWidth: string
- rows: string
- childAspect: string or number

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, measure, arrange.

Example:
```
we:Grid ( PROP ( NAME "minChildWidth", VALUE "90px" ), PROP ( NAME "gap", VALUE "200" ), PROP ( NAME "width", VALUE "100%" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "One" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Two" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Three" ) ) )
```
<!-- topic: components/we:Card -->
# we:Card

A ground with an edge around things that go together.

Properties:
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)
- variant: string
- size: xs | sm | md | lg | xl

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Card ( PROP ( NAME "bg", VALUE "surface" ), PROP ( NAME "p", VALUE "400" ), PROP ( NAME "gap", VALUE "200" ), PROP ( NAME "width", VALUE "220px" ), we:text ( PROP ( NAME "variant", VALUE "heading-sm" ), TEXT "Ladder" ), we:text ( PROP ( NAME "color", VALUE "text-muted" ), TEXT "at Joe" ) )
```
<!-- topic: components/we:Canvas -->
# we:Canvas

A sheet of a size of its own, on which each thing has its place. The sheet grows and shrinks with the room.

Properties:
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)
- artboard: object
- fit: contain | none | stretch | scale

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, measure.

Example:
```
we:Canvas ( PROP ( NAME "artboard", OBJECT ( ENTRY ( NAME "width", VALUE 400 ), ENTRY ( NAME "height", VALUE 160 ) ) ), PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "width", VALUE "100%" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), PROP ( NAME "x", VALUE 20 ), PROP ( NAME "y", VALUE 20 ), we:text ( TEXT "Here" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), PROP ( NAME "x", VALUE 230 ), PROP ( NAME "y", VALUE 80 ), we:text ( TEXT "And there" ) ) )
```
<!-- topic: components/we:Deck -->
# we:Deck

Several things side by side, or one after the other.

Properties:
- view: spread | stack
- showViewToggle: boolean
- spreadLabel: string
- stackLabel: string
- index: number
- endText: string
- label: string
- minItemWidth: string
- stackWidth: string
- gap: string

Events: click, viewChange, move, end.

Example:
```
we:Deck ( PROP ( NAME "minItemWidth", VALUE "80px" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "One" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Two" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Three" ) ) )
```
<!-- topic: components/we:CollapsedContent -->
# we:CollapsedContent

Something long, of which one sees the beginning.

Properties:
- collapsed: boolean
- showToggle: boolean
- icon: string
- maxHeight: string
- fadeColor: string

Events: click, expandClick.

Example:
```
we:CollapsedContent ( PROP ( NAME "collapsed", VALUE true ), PROP ( NAME "maxHeight", VALUE "60px" ), PROP ( NAME "showToggle", VALUE true ), we:Column ( PROP ( NAME "gap", VALUE "200" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "One" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Two" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Three" ) ) ) )
```
<!-- topic: components/we:FlipCard -->
# we:FlipCard

A card with a front and a back, that turns when it is pressed.

Properties:
- width: string
- height: string
- flipOnHover: boolean
- flipDuration: string
- wobbleOnHover: boolean
- wobbleDegree: number

Events: click. Slots: front, back.

Example:
```
we:FlipCard ( PROP ( NAME "width", VALUE "200px" ), PROP ( NAME "height", VALUE "90px" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), PROP ( NAME "width", VALUE "100%" ), PROP ( NAME "height", VALUE "100%" ), SLOT front, we:text ( TEXT "The question" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), PROP ( NAME "width", VALUE "100%" ), PROP ( NAME "height", VALUE "100%" ), SLOT back, we:text ( TEXT "The answer" ) ) )
```
<!-- topic: components/we:scroll-area -->
# we:scroll-area

A box one can scroll in.

Properties:
- maxHeight: string
- maxWidth: string
- pin: end
- jump: start | end | both
- settle: end
- step: x
- nearStart: number
- nearEnd: number

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:scroll-area ( PROP ( NAME "maxHeight", VALUE "70px" ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "One" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Two" ) ), we:Card ( PROP ( NAME "bg", VALUE "surface-sunken" ), PROP ( NAME "p", VALUE "300" ), we:text ( TEXT "Three" ) ) )
```
<!-- topic: components/we:tooltip -->
# we:tooltip

A word that comes when the pointer rests on something.

Properties:
- content: string
- placement: left | right | top | bottom | top-start | top-end | bottom-start | bottom-end | left-start | left-end | right-start | right-end

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, toggle. Slots: content.

Example:
```
we:tooltip ( PROP ( NAME "content", VALUE "It is at Joe" ), we:button ( PROP ( NAME "variant", VALUE "soft" ), TEXT "Ladder" ) )
```
<!-- topic: components/we:popover -->
# we:popover

A small sheet beside what was pressed.

Only the views that come with the browser may use it. It can open by itself over the whole browser. In a view of a space a sentence stands in its place.
<!-- topic: components/we:modal -->
# we:modal

A window over all, until it is closed.

Only the views that come with the browser may use it. It lies over the whole browser. In a view of a space a sentence stands in its place.
<!-- topic: components/we:drawer -->
# we:drawer

A sheet from the edge, over all, until it is closed.

Only the views that come with the browser may use it. It lies over the whole browser. In a view of a space a sentence stands in its place.
<!-- topic: components/we:docked-drawer -->
# we:docked-drawer

A sheet at the edge of its own box, over it or beside it.

Properties:
- open: boolean
- side: left | right | top | bottom
- mode: overlay | push
- label: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:Row ( PROP ( NAME "position", VALUE "relative" ), PROP ( NAME "height", VALUE "90px" ), PROP ( NAME "width", VALUE "100%" ), PROP ( NAME "bg", VALUE "surface-sunken" ), we:docked-drawer ( PROP ( NAME "open", VALUE true ), PROP ( NAME "side", VALUE "right" ), PROP ( NAME "mode", VALUE "push" ), PROP ( NAME "width", VALUE "140px" ), PROP ( NAME "p", VALUE "200" ), TEXT "At the edge" ) )
```
<!-- topic: components/we:AvatarStack -->
# we:AvatarStack

Several faces, one half behind the other.

Properties:
- avatars: list
- max: number
- size: xs | sm | md | lg | xl | xxl | xxs
- overlap: number
- edge: string
- fill: vivid
- edgeWidth: string
- ringWidth: string

Events: click.

Example:
```
we:AvatarStack ( PROP ( NAME "max", VALUE 3 ), PROP ( NAME "avatars", LIST ( OBJECT ( ENTRY ( NAME "hash", VALUE "did:1" ), ENTRY ( NAME "initials", VALUE "MK" ) ), OBJECT ( ENTRY ( NAME "hash", VALUE "did:2" ), ENTRY ( NAME "initials", VALUE "JO" ) ), OBJECT ( ENTRY ( NAME "hash", VALUE "did:3" ), ENTRY ( NAME "initials", VALUE "PR" ) ), OBJECT ( ENTRY ( NAME "hash", VALUE "did:4" ), ENTRY ( NAME "initials", VALUE "KO" ) ) ) ) )
```
<!-- topic: components/we:Search -->
# we:Search

One line to look for something.

Properties:
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)
- placeholder: string
- value: string
- debounce: number

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, search.

Example:
```
we:Search ( PROP ( NAME "placeholder", VALUE "Look for a thing" ) )
```
<!-- topic: components/we:Select -->
# we:Select

One of a list that opens, with its name in front.

Properties:
- options: list
- value: string
- placeholder: string
- searchable: boolean
- label: string
- size: xs | sm | md | lg | xl
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:Select ( PROP ( NAME "options", LIST ( OBJECT ( ENTRY ( NAME "label", VALUE "Apple" ), ENTRY ( NAME "value", VALUE "apple" ) ), OBJECT ( ENTRY ( NAME "label", VALUE "Pear" ), ENTRY ( NAME "value", VALUE "pear" ) ), OBJECT ( ENTRY ( NAME "label", VALUE "Plum" ), ENTRY ( NAME "value", VALUE "plum" ) ) ) ), PROP ( NAME "value", VALUE "plum" ), PROP ( NAME "label", VALUE "Fruit" ) )
```
<!-- topic: components/we:Combobox -->
# we:Combobox

One of a list, found by writing.

Properties:
- options: list
- value: string
- placeholder: string
- size: xs | sm | md | lg | xl
- reverse: boolean
- dividers: solid | dashed | dotted | double (or another boolean or string)

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change.

Example:
```
we:Combobox ( PROP ( NAME "options", LIST ( OBJECT ( ENTRY ( NAME "label", VALUE "Apple" ), ENTRY ( NAME "value", VALUE "apple" ) ), OBJECT ( ENTRY ( NAME "label", VALUE "Pear" ), ENTRY ( NAME "value", VALUE "pear" ) ), OBJECT ( ENTRY ( NAME "label", VALUE "Plum" ), ENTRY ( NAME "value", VALUE "plum" ) ) ) ), PROP ( NAME "value", VALUE "" ), PROP ( NAME "placeholder", VALUE "Fruit" ) )
```
<!-- topic: components/we:DropdownMenu -->
# we:DropdownMenu

A button with a menu behind it.

Properties:
- heading: object
- searchable: boolean
- searchPlaceholder: string
- placement: left | right | top | bottom | top-start | top-end | bottom-start | bottom-end | left-start | left-end | right-start | right-end
- trigger: click | context
- triggerLabel: string
- triggerIcon: string
- triggerVariant: soft | solid | outline | ghost | bare
- triggerTone: neutral | accent | success | warning | danger | red | orange | yellow | lime | green | teal | cyan | blue | purple | pink
- triggerTitle: string
- size: xs | sm | md | lg | xl
- itemSize: xs | sm | md | lg | xl
- items: list

Events: click, select.

Example:
```
we:DropdownMenu ( PROP ( NAME "triggerLabel", VALUE "More" ), PROP ( NAME "items", LIST ( OBJECT ( ENTRY ( NAME "id", VALUE "edit" ), ENTRY ( NAME "label", VALUE "Edit" ), ENTRY ( NAME "icon", VALUE "pencil" ) ), OBJECT ( ENTRY ( NAME "type", VALUE "divider" ) ), OBJECT ( ENTRY ( NAME "id", VALUE "gone" ), ENTRY ( NAME "label", VALUE "Delete" ), ENTRY ( NAME "tone", VALUE "danger" ) ) ) ) )
```
<!-- topic: components/we:Calendar -->
# we:Calendar

A month, with the days on which something is.

Properties:
- value: string
- events: list

Events: click, select.

Example:
```
we:Calendar ( PROP ( NAME "value", VALUE "2026-12-31" ), PROP ( NAME "events", LIST ( OBJECT ( ENTRY ( NAME "date", VALUE "2026-12-24" ), ENTRY ( NAME "label", VALUE "Dinner" ) ) ) ) )
```
<!-- topic: components/we:CodeEditor -->
# we:CodeEditor

A text of JSON or CSS to read or write, with its colours.

Properties:
- code: string
- language: json | css
- readOnly: boolean
- maxHeight: string

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, change, save, ready, searchMatches.

Example:
```
we:CodeEditor ( PROP ( NAME "code", VALUE "{\n  \"name\": \"Ladder\"\n}" ), PROP ( NAME "language", VALUE "json" ), PROP ( NAME "maxHeight", VALUE "160px" ) )
```
<!-- topic: components/we:AgentSteps -->
# we:AgentSteps

What an agent did, step by step.

Properties:
- steps: list
- running: boolean

Events: click.

Example:
```
we:AgentSteps ( PROP ( NAME "running", VALUE true ), PROP ( NAME "steps", LIST ( OBJECT ( ENTRY ( NAME "tool", VALUE "query" ), ENTRY ( NAME "target", VALUE "Ladder" ), ENTRY ( NAME "outcome", VALUE "ok" ) ), OBJECT ( ENTRY ( NAME "tool", VALUE "query" ), ENTRY ( NAME "target", VALUE "Saw" ), ENTRY ( NAME "outcome", VALUE "running" ) ) ) ) )
```
<!-- topic: components/we:CountMark -->
# we:CountMark

A sign with a number, for how many like something.

Properties:
- icon: string
- count: number
- mine: boolean
- size: xs | sm | md
- countTone: text | glyph
- countFirst: boolean
- emphasis: quiet | present
- label: string
- disabled: boolean

Events: click, press.

Example:
```
we:CountMark ( PROP ( NAME "icon", VALUE "heart" ), PROP ( NAME "count", VALUE 4 ), PROP ( NAME "mine", VALUE true ) )
```
<!-- topic: components/we:SignalControl -->
# we:SignalControl

A way to say what one thinks of something: a sign, a rating or a line.

Properties:
- signalType: object
- size: xs | sm | md
- signals: list
- myDids: list
- disabled: boolean
- preview: boolean

Events: click, signal.

Example:
```
we:SignalControl ( PROP ( NAME "signalType", OBJECT ( ENTRY ( NAME "icon", VALUE "star" ), ENTRY ( NAME "rangeMin", VALUE 0 ), ENTRY ( NAME "rangeMax", VALUE 5 ), ENTRY ( NAME "step", VALUE 1 ), ENTRY ( NAME "mode", VALUE "rating" ) ) ), PROP ( NAME "signals", LIST (  ) ), PROP ( NAME "myDids", LIST ( VALUE "did:1" ) ) )
```
<!-- topic: components/we:BlockRenderer -->
# we:BlockRenderer

What somebody wrote with the editor of WE, to read.

Properties:
- editorState: string or list or object
- dataset: object
- blockDrag: object

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click.

Example:
```
we:BlockRenderer ( PROP ( NAME "editorState", LIST ( OBJECT ( ENTRY ( NAME "_type", VALUE "block" ), ENTRY ( NAME "text", VALUE "Written with the editor." ) ), OBJECT ( ENTRY ( NAME "_type", VALUE "block" ), ENTRY ( NAME "text", VALUE "And a second line." ) ) ) ) )
```
<!-- topic: components/we:BlockComposer -->
# we:BlockComposer

The editor of WE: text, lists, pictures and more, block by block.

Properties:
- placeholder: string
- editorState: string or list or object
- dataset: object
- kind: string
- container: string
- respondsTo: string
- post: string
- mentions: list
- collaborate: string
- autoFocus: boolean
- focusToken: object
- handles: boolean
- compact: boolean
- framed: boolean

It takes the properties for place and look too: get_documentation(topic="components/look").

Events: click, submit, save, saved, saveFailed, ready, dirtyChange.

Example:
```
we:BlockComposer ( PROP ( NAME "placeholder", VALUE "Write something" ), PROP ( NAME "compact", VALUE true ) )
```
<!-- topic: components/we:GraphView -->
# we:GraphView

Points and the lines between them. Here it draws those it is given (`static`), and the canvas of a template.

Properties:
- seeds: object
- height: string

Events: click.

Example:
```
we:GraphView ( PROP ( NAME "seeds", OBJECT ( ENTRY ( NAME "source", VALUE "static" ), ENTRY ( NAME "options", OBJECT ( ENTRY ( NAME "nodes", LIST ( OBJECT ( ENTRY ( NAME "id", VALUE "a" ), ENTRY ( NAME "label", VALUE "Hall" ) ), OBJECT ( ENTRY ( NAME "id", VALUE "b" ), ENTRY ( NAME "label", VALUE "Roof" ) ), OBJECT ( ENTRY ( NAME "id", VALUE "c" ), ENTRY ( NAME "label", VALUE "Door" ) ) ) ), ENTRY ( NAME "edges", LIST ( OBJECT ( ENTRY ( NAME "source", VALUE "a" ), ENTRY ( NAME "target", VALUE "b" ) ), OBJECT ( ENTRY ( NAME "source", VALUE "a" ), ENTRY ( NAME "target", VALUE "c" ) ) ) ) ) ) ) ), PROP ( NAME "height", VALUE "220px" ) )
```
<!-- topic: components/we:ImageCrop -->
# we:ImageCrop

A picture to cut, turn and flip.

Properties:
- src: string
- fileName: string
- aspect: number
- maxSize: number
- outputType: string
- quality: number
- frameRadius: number
- previews: list

Events: click, ready.

Example:
```
we:ImageCrop ( PROP ( NAME "src", VALUE "https://example.org/picture.jpg" ), PROP ( NAME "aspect", VALUE 1.6 ) )
```
<!-- topic: components/we:EditableImage -->
# we:EditableImage

A picture one can take another one for.

Only the views that come with the browser may use it. It opens a window over the browser, and fetches its picture itself. In a view of a space a sentence stands in its place.
<!-- topic: components/we:ImageLightbox -->
# we:ImageLightbox

Pictures over all, one after the other.

Only the views that come with the browser may use it. It lies over the whole browser. In a view of a space a sentence stands in its place.
<!-- topic: components/we:AudioVisualiser -->
# we:AudioVisualiser

A sound as a row of bars, with a button to play it.

Only the views that come with the browser may use it. It fetches its sound itself, and that can be asked of this machine too. In a view of a space a sentence stands in its place.
<!-- topic: components/we:CaptureBar -->
# we:CaptureBar

A line to write in, to speak into, or to bring a file. It says what was pressed and records nothing itself.

Only the views that come with the browser may use it. It can open the camera. In a view of a space a sentence stands in its place.
<!-- topic: components/we:CapturePad -->
# we:CapturePad

A large button to hold and speak. It says what was pressed and records nothing itself.

Only the views that come with the browser may use it. It can open the camera. In a view of a space a sentence stands in its place.
<!-- topic: components/we:ToastContainer -->
# we:ToastContainer

Where short messages come and go, at the edge of the window.

Only the views that come with the browser may use it. It stands over the browser, where the browser itself says something. In a view of a space a sentence stands in its place.
<!-- topic: components/we:RecordForm -->
# we:RecordForm

A form for one thing of any kind.

Only the views that come with the browser may use it. What is written in it would go into the place without a question. In a view of a space a sentence stands in its place.
<!-- topic: components/coasys:TreeCanvas -->
# coasys:TreeCanvas

The things of a place as cards, and the connections between them as trees. It keeps itself right.

Properties:
- shapes: list
- link: string
- whole: boolean

Events: click.

Example:
```
html:div ( PROP ( NAME "styles", OBJECT ( ENTRY ( NAME "height", VALUE "260px" ) ) ), coasys:TreeCanvas ( PROP ( NAME "shapes", LIST ( VALUE "DiscussionTopic", VALUE "Question", VALUE "ActionItem" ) ), PROP ( NAME "link", VALUE "Relationship" ) ) )
```
<!-- topic: components/coasys:DnaMap -->
# coasys:DnaMap

What a place is made of: its modules, its models and how things move on.

Only the views that come with the browser may use it. It changes what a place is made of. In a view of a space a sentence stands in its place.
<!-- topic: components/coasys:CallMedia -->
# coasys:CallMedia

The people in a call: their pictures, or their faces.

Only the views that come with the browser may use it. It shows the pictures of a call. In a view of a space a sentence stands in its place.
<!-- topic: components/coasys:CallConnection -->
# coasys:CallConnection

How the sound and the pictures of a call go, and servers of one’s own for that.

Only the views that come with the browser may use it. It changes how a call is carried. In a view of a space a sentence stands in its place.
