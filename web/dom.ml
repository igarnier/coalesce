(* The web UI's virtual DOM (n230e9a9): Vdom, except that every text
   node shows its string through Shown.for_people (control and invisible
   characters escaped, what is ordinary in people's text kept), so that no
   path from the board to the page shows them raw. The web's modules use
   this, never Vdom directly (test/web checks it). Attributes are left as
   they are: an input's value must come back as it was. *)

include Vdom

let people s = Coalesce_core.Shown.to_string (Coalesce_core.Shown.for_people s)
let text ?key s = Vdom.text ?key (people s)
let txt_span ?key ?a s = Vdom.txt_span ?key ?a (people s)

(* A one-line value (a title, a label, a field, a link's target): every
   character Shown escapes, escaped, bidi controls and joiners included. *)
let line ?key s = Vdom.text ?key (Coalesce_core.Shown.to_string (Coalesce_core.Shown.inline s))
let line_span ?key ?a s = Vdom.txt_span ?key ?a (Coalesce_core.Shown.to_string (Coalesce_core.Shown.inline s))
