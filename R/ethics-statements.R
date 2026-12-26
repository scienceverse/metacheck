# Which sentences are an ethics statement, and of what kind?
#
# ethics_check looks for a statement in every sentence of a paper. The
# patterns were tried on the sentences of 51,081 journal articles from 34
# collections (December 2026). There, articles without a statement often had
# one the search did not know (a committee with another name, the approval of
# a ministry or a university, a permit, the law on animal experiments), and
# some sentences were taken for a statement because of an abbreviation (the
# grant "ANR-10-LABX-0087 IEC", intestinal epithelial cells) or the editorial
# board of the journal "Animal Cognition".
#
# The kinds, from strongest to weakest; a sentence gets the first that fits:
#
# - approval: an ethics committee (of any name) approved or reviewed the study
# - permit: another authority approved the study, or a permit or licence
# - not_needed: no approval was needed, the study was exempt, or the paper says
#   that it had no people or animals
# - rules: the study followed ethical rules, or the law on animal research
#
# A pattern for rules or for the approval of another authority also fits
# sentences that discuss ethics, so these must be about a study: they name
# what was done ("the study", "all procedures", "participants were treated").
# Under a heading about ethics, shorter sentences count too ("Not applicable.",
# "This study was approved by MIT.").
#
# How well it works: of 2,013 of these articles in English that had not been used
# to write the patterns, language-model readers found a statement in 1,112; the
# search found 1,083 of them (97%; the earlier search: 1,035, 93%), and found one
# in 24 of the 901 articles without (earlier: 16). A few patterns were added after
# this test ("caught under license", "bioethics approval").

.es_body <- "(?:committees?|boards?|panels?|commissions?|councils?|sub-?committees?)"
.es_study <- r"---(\b(?:(?:stud(?:y|ies)|collect\w*|locations?|species|(?:routine|clinical|anonymi[sz]ed|patient)\s+data|protocols?|procedures?|experiments?|experimental|experimentation|research|methods?|data\s+collection|trials?|project|fieldwork|field\s?work|sampling|handling|captur\w+|trapping|sampled|investigations?|surveys?|interviews?|cadavers?|cadaver\s+study|animals?|mice|rats|monkeys|birds|fish|participants|subjects|patients|children|consent)\b))---"
.es_institution <- r"---(\b(?:universit\w+|institut\w+|department|minist\w+|college|hospital|council|committees?|boards?|authorit\w+|agency|agencies|office|government\w*|regierungspr\w+|landes\w+|administration|zoo|school|faculty|commission|directorate|bureau|veterinary|services?|regierung|cent(?:re|er)\s+for\s+research\s+data|sub-?committee|national\s+parks?|forest|wildlife)\b)---"
.es_approved <- r"---(\b(?:approv(?:ed|al)|authori[sz]ed|authori[sz]ation|licen[sc]ed|permitted|permission|sanctioned|clearance|cleared|granted|endorsed)\b)---"

# what a committee did, or what was put before it; a committee can also be the
# topic of a sentence ("robots need the advice of clinical ethics committees")
.es_act <- r"---(\b(?:approv\w*|appro?u?v\w*|aprob\w*|aprov\w*|genehmig\w*|goedgekeurd|review(?:ed|ing)|permi\w+|authori[sz]\w+|clear(?:ed|ance)|exempt\w*|waive\w*|grant\w*|accept\w*|endors\w+|sanctioned|submitted|registered|obtained|given|received|issued|passed|conducted\s+by|evaluated|assessed|examined|certif\w+|consent\w*|accord\w*|compl(?:y|ied|ies|ian\w+)|adher\w+|follow\w*|guidelines?|regulations?|standards|under|protocols?|procedures?|experiments?|stud(?:y|ies)|project|number|no|nr|ref\w*|code|id|participants|subjects|vote|decision|opinion|requirements?|conform\w*)\b|\d{3,}|^\W*(?:\S+\s+){0,9}\S+\W*$)---"

.es_patterns <- list(
  approval = c(
    # a committee named after ethics, in either order, with words in between
    # ("Ethical Review Process Applications Panel", "Committee for Research
    # Ethics")
    paste0(r"---(\b(?:bio)?ethic(?:s|al)?\W+(?:[\w-]+\W+){0,4}?)---", .es_body, r"---(\b)---"),
    r"---(\bethics\s+(?:(?:and|&)\s+)?(?:[\w-]+\s+){0,3}?(?:offices?|services?|bod(?:y|ies)|units?|authorit(?:y|ies)|agency)\b(?!\s+of\s+knowledge))---",
    paste0(r"---(\b)---", .es_body, r"---(\s+(?:of|for|on)\s+(?:the\s+)?(?:[\w-]+\s+(?:and\s+|&\s+)?){0,4}?(?:bio)?ethics?\b)---"),
    r"---(\bethik-?kommission|\bcomit\S\s+(?:\S+\s+){0,3}?(?:d\S\s?|de\s+|di\s+)\S?th?i(?:que|ca)\b|\bcomitato\s+etico|\bcommissione\s+etic[oa]|\bcomit\S\s+de\s+protection\s+des\s+personnes|medisch[- ]ethische\s+toetsing)---",
    r"---(\b(?:institut(?:e|es|ion|ions|ional)(?:'s)?|internal|independent)\W+(?:[\w-]+\W+){0,3}?review\s+(?:boards?|committees?|panels?)\b|\breview\s+boards?\b[^.]{0,30}\bapprov|\binstitutional\s+(?:ethic\w*|human)\b[^.]{0,40}\b(?:committee|board))---",
    r"---(\bIRBs?\b(?!-?\d{4,}\s*(?:robot|ABB)))---",
    # human subjects
    paste0(r"---(\bhuman\s+(?:subjects?|research|participants?|investigations?|experiment\w*|studies)\W+(?:[\w-]+\W+){0,4}?)---", .es_body, r"---(\b)---"),
    paste0(r"---(\b(?:committee|board|office|panel)\s+(?:for|of|on)\s+(?:[\w-]+\s+){0,6}?(?:human\s+(?:subjects?|research|participants?|beings|experiment\w*)|research\s+(?:subjects|participants|involving\s+human)|humans\s+as\s+experimental))---"),
    r"---(\bhuman\s+(?:subjects?|research|participants?)\s+protections?\b|\bprotection\s+(?:of|for)\s+(?:the\s+)?(?:human\s+(?:subjects?|participants?)|(?:persons|people)))---",
    # animals
    r"---(\banimals?\s+(?:commission|committee)\b|\banimals?\s+(?:[\w-]+\s+){0,4}?(?:ethic\w*|care|use|welfare|experiment\w*|research|studies|advisory|protection)\s+(?:[\w-]+\s+){0,4}?(?:committees?|boards?|panels?|commissions?|bod(?:y|ies))\b|\b(?:committee|board|panel|commission)\s+(?:on|for|of)\s+(?:the\s+)?(?:[\w-]+\s+){0,4}?animals?\b|\bcare\s+and\s+use\s+committee)---",
    r"---(\bIACUCs?\b|\bAWERB\b|\bA?CUC\b(?=[^.]{0,60}(?:approv|protocol))|\bdierexperimentencommissie|\binstantie\s+voor\s+dierenwelzijn|\btierversuchskommission|\btierschutzkommission)---",
    # abbreviations that also mean something else: only beside the words of an
    # approval
    r"---((?-i:\b(?:IEC|H?REC|REB|ERB|DEC|METC|MREC|CPP|CEEA|IvD|IVD|TVK|TvK|CEP|NRES|JEPeM)\b)[^.]{0,60}\b(?:ethic\w*|approv\w*|institutional|clear(?:ed|ance)|reviewed)\b|\b(?:ethic\w*|approv\w*|institutional|clear(?:ed|ance)|reviewed)\b[^.]{0,60}(?-i:\b(?:IEC|H?REC|REB|ERB|DEC|METC|MREC|CPP|CEEA|IvD|IVD|TVK|TvK|CEP|NRES|JEPeM)\b))---",
    # approval without the name of the committee
    r"---(\b(?:passed|underwent|received|completed)\b[^.]{0,60}\bethic\w*\s+(?:review|assessment)\b)---",
    r"---(\b(?:bio)?ethic(?:s|al)?\s+(?:\w+\s+){0,2}?(?:approvals?|clearance|permission|authori[sz]ation|consent\s+was|certificate|vote|votum|permits?)\b|\bethically\s+(?:approved|reviewed|cleared)|\bethics?\s+(?:protocols?|applications?|proposals?|reference|number|ref|code|id)\b)---",
    r"---(\b(?:approv\w+|reviewed\s+(?:and\s+\w+\s+)?by|cleared|clearance|waived|authori[sz]ed)\b[^.]{0,120}\b(?:bio)?ethic(?:s|al)?\b|\b(?:bio)?ethic(?:s|al)\b[^.]{0,80}\b(?:approved|cleared|waived|granted)\b)---",
    r"---(\bapproved\s+by\s+(?:the\s+|our\s+)?(?:local|institutional|independent|review|research|internal|departmental)\b|\bapproved\s+(?:under|protocol|as\s+protocol)\b[^.]{0,60}\d)---"
  ),
  not_needed = c(
    r"---(\b(?:no|not|nor|without|neither|n't)\b[^.]{0,80}\b(?:requir\w*|need\w*|demand\w*|necessary|mandatory|subject\s+to|applicable|sought|obligatory)\b[^.]{0,80}\b(?:ethic\w*|IRB|institutional\s+review|animal\s+(?:care|use|experiment\w*))\b)---",
    r"---(\b(?:ethic\w*|IRB|institutional\s+review)\b[^.]{0,80}\b(?:not|n't|never|un)\s?(?:\w+\s+){0,3}(?:requir\w*|need\w*|necessary|mandatory|applicable|sought|obligatory|obtained|relevant|provided|requested)\b|\b(?:ethic\w*|IRB)\s+(?:review|approval)\b(?:\s+\w+){0,2}\s+(?:(?:is|was|were|are|been)\s+waived|(?:is|was)\s+inapplicable)\b|\b(?:not|n't)\s+(?:have|obtain|seek|request)\s+(?:\w+\s+)?ethic\w*\s+(?:approval|review|clearance))---",
    r"---(\bno\s+(?:[\w-]+\s+){0,3}(?:ethic\w*|IRB)\s+(?:[\w-]+\s+){0,2}(?:approval|review|permission|clearance|regulations?)\b)---",
    r"---(\bexempt(?:ed|ion)?\b[^.]{0,80}\b(?:ethic\w*|IRB|review|human\s+(?:subjects|research)|45\s+CFR)\b|\b(?:ethic\w*|IRB|review\s+board)\b[^.]{0,80}\bexempt\w*|\bdeemed\s+(?:to\s+be\s+)?exempt\b|\b(?:ethic\w*)\s+(?:review\s+)?waiver)---",
    r"---(\bno\s+ethics\b[^.]{0,40}\b(?:statement|approval|review)\b[^.]{0,20}\b(?:needed|required|necessary)\b)---",
    # the study had no people or animals
    r"---(\b(?:article|paper|manuscript|study|research|work|review|chapter|authors?|we)\b[^.]{0,40}\b(?:not|n't|never)\s+(?:\w+\s+)?(?:contain|involve|include|report|use|perform|conduct|carry\s+out)\w*\s+(?:\w+\s+){0,4}?(?:(?:studies|research|experiments?|work|data)\s+(?:\w+\s+){0,3}?)?(?:humans?|animals?)\b(?:\s+(?:or|and|nor)\b|\s+(?:participants?|subjects?|experiment\w*|stud(?:y|ies)|research|data|material|tissue)|\s*[.;,]?\s*$))---",
    r"---(\b(?:no|neither)\s+(?:\w+\s+)?(?:humans?|animals?)\s*(?:\w+\s+)?(?:,|or|and|nor|/)\s*(?:\w+\s+)?(?:humans?(?:/animals?)?|animals?)\b(?:\s+\w+){0,4}\s+(?:was|were|has|have|is|are)\s+(?:been\s+)?(?:\w+\s+)?(?:involved|used|handled|included|performed|conducted|harmed|studied))---"
  ),
  permit = c(
    paste0(r"---(\b(?:approval|permission|authori[sz]ation|clearance|licen[cs]es?|permits?)\b[^.]{0,80}\b(?:obtained|granted|received|given|issued|provided)\b[^.]{0,120}?)---", .es_institution),
    paste0(.es_approved, r"---(\s+by\s+(?:the\s+)?(?:[\w-]+\s+){0,5}?(?:universit\w+|institut\w+|minist\w+|regierungspr\w+|data\s+protection\s+agency|health\s+service|(?:social\s+science\s+)?data\s+services?|cent(?:re|er)\s+for\s+research\s+data|regierung|sub-?committee)[^.]{0,200}\b(?:study|protocol|experiment|procedure|research)\w*)---"),
    paste0(r"---(\b(?:permits?|licen[cs]es?|authori[sz]ation)\b[^.]{0,40}?(?:\b(?:nos?|nr|numbers?|ref|id)\b\.?|#|)---", "\u2116", r"---(|:)(?:\s*[^.]{0,8}[A-Z0-9][\w/.-]*\d|\s*$))---"),
    r"---(\bunder\s+(?:[\w-]+\s+){0,4}?(?:permits?|licen[cs]es?)\s+[A-Z0-9][\w/-]*\d|\b(?:caught|captured|trapped|handled|ringed|banded|tagged|collected|sampled|bled|performed|conducted|carried\s+out)\b[^.]{0,60}\bunder\s+(?:an?\s+|the\s+)?(?:[\w-]+\s+)?(?:permits?|licen[cs]es?)\b)---",
    r"---(\b(?:research|collecti(?:ons?|ng)|capture|trapping|ringing|banding|field\s?work|field|sampling|scientific|handling|wildlife|project|personal)\s+(?:permits?|licen[cs]es?)\b)---",
    r"---(\b(?:under|with|had)\s+(?:the\s+)?(?:appropriate|necessary|relevant|required|all)\s+(?:[\w-]+\s+){0,2}(?:permits?|permissions?|licen[cs]es?)\b|\b(?:necessary|required|relevant|appropriate)\s+(?:permits?|permissions?)\b[^.]{0,40}\bobtained)---",
    # "We thank the landowners for permission to work on their land"
    r"---(\b(?:thank\w*|grateful|gave|given|grant\w*|obtain\w*|receiv\w*|had|with|provid\w*)\b[^.]{0,200}\bper(?:missions?|mits?)\s+(?:to|for)\s+(?:us\s+to\s+)?(?:work\s+(?:on|in|at|with)|conduct\w*|collect\w*|carry\w*|captur\w*|catch\w*|study\w*|sampl\w*|undertak\w*|perform\w*|fieldwork|field\s+work)|\bthank\w*\b[^.]{0,140}\bfor\s+(?:\w+\s+){0,3}?(?:permitting|authori[sz]ing)\b[^.]{0,40}\b(?:study|research|work|sampling|collection|access))---"
  ),
  rules = c(
    r"---(\b(?:APA|psychological\s+association)(?:'s)?\s+(?:ethic\w*|code\b|guidelines\s+(?:for|on)\s+(?:the\s+)?(?:ethic|treat|human))|\bethics\s+for\s+(?:the\s+)?treatment\s+of|\bdeclaration\s+of\s+helsinki|\bhelsinki\s+declaration|\bbelmont\s+report)---",
    # the law and the guidelines on animal research
    r"---(\banimals?\s*[(\[]\s*scientific\s+procedures|2010/63|86/609|\bhome\s+office\b[^.]{0,60}\b(?:licen[cs]e|regulations?|act|guidelines|project)\b|\bguide\s+(?:for|to)\s+the\s+care\s+and\s+use|\bcouncil\s+on\s+animal\s+care|\btierschutzgesetz|\bARRIVE\s+guidelines)---",
    paste0(r"---(\b(?:accordance|complian\w+|compl(?:y|ied)|conform\w*|adher\w+|followed|following|according\s+to|in\s+line|approved|under)\b[^.]{0,120}\b(?:animal\s+(?:[\w-]+\s+){0,3}?(?:protocols?|permits?|authori[sz]ation|guidelines|regulations?|legislation|laws?|acts?|standards)|(?:guidelines|regulations?|laws?|legislation|standards|principles|recommendations|rules)\s+(?:[\w-]+\s+){0,6}?(?:animals?|human\s+subjects|human\s+participants|human\s+research|mammals|birds|fish(?:es)?)))---"),
    r"---(\b(?:guidelines|regulations?|laws?|legislation|standards|principles)\s+(?:[\w-]+\s+){0,6}?(?:care|use|welfare|treatment|handling)\s+(?:[\w-]+\s+){0,4}?(?:animals?|human\s+subjects)\b[^.]{0,60}\b(?:were|was|have\s+been)\s+(?:\w+\s+)?(?:followed|adhered|observed|respected|met)\b|\b(?:accordance|complian\w+|compl(?:y|ied)|following|according\s+to)\b[^.]{0,80}\bhuman\s+(?:subjects?|participants?)\s+(?:\w+\s+)?(?:guidelines|protocols?|regulations?|policy|policies|requirements)\b|\b(?:accordance|complian\w+|compl(?:y|ied))\s+with\s+(?:the\s+)?(?:current\s+|local\s+|national\s+)?(?:APA|American\s+Psychological\s+Association)(?:'s)?\s+(?:\w+\s+)?(?:guidelines|standards)\b)---"
  )
)
# the same, but only in a sentence that names what was done in a study
.es_patterns_study <- list(
  # "No specific permissions were required for these locations"
  not_needed = r"---(\bno\s+(?:[\w-]+\s+){0,4}?(?:permits?|permissions?|licen[cs]es?|authori[sz]ations?|approvals?)\s+(?:[\w-]+\s+){0,4}?(?:(?:was|were|is|are)\s+)?(?:required|needed|necessary)\b|(?<!\bwho\s)\b(?:(?:does|do|did)\s+not|n't)\s+(?:require|need)\s+(?:[\w-]+\s+){0,3}?(?:permits?|permissions?|licen[cs]es?|authori[sz]ation|approval)\b|\b(?:permits?|permissions?|licen[cs]es?|authori[sz]ation|approval)\s+(?:was|were|is|are)\s+(?:therefore\s+|thus\s+)?not\s+(?:required|needed|necessary)\b)---",
  permit = paste0(.es_approved, r"---([^.]{0,40}\b(?:by|from|of|under)\b[^.]{0,120}?)---", .es_institution,
                  "|", .es_institution, r"---([^.]{0,40}?\s(?:has\s+|have\s+|had\s+)?(?:approved|authori[sz]ed|permitted|licensed|cleared)\s+(?:the|this|our|all|these)\s+(?:\w+\s+){0,2}?(?:stud(?:y|ies)|protocols?|research|project|experiments?|procedures?|trial)\b)---"),
  rules = r"---(\b(?:accordance|accordingly|complian\w+|compl(?:y|ies|ied)|conform\w*|adher\w+|follow(?:ed|ing|s)?|according\s+to|in\s+line\s+with|consistent\s+with|agreement\s+with|met|meets?|under)\b[^.]{0,120}\b(?:ethic(?:s|al)?\W+(?:[\w-]+\W+){0,5}?(?:guidelines?|standards?|principles?|rules?|regulations?|requirements?|codes?|protocols?|practices?|conduct|procedures?|policies)|code\s+of\s+(?:ethics|conduct)|(?:guidelines?|standards?|principles?|rules?|codes?)\s+(?:of|for|on)\s+(?:[\w-]+\s+){0,4}?ethic\w*)|\bethical\s+(?:[\w-]+\s+)?(?:guidelines?|standards?|principles?|rules?|requirements?|considerations)\b[^.]{0,80}\b(?:was|were|have\s+been)\s+(?:\w+\s+)?(?:followed|adhered|observed|respected|met|applied|taken\s+into))---"
)

# the kinds, the strongest first
.es_kinds <- c("approval", "not_needed", "permit", "rules")

# not a statement, whatever else the sentence says: the editorial board, the
# committee on publication ethics, approval of the manuscript, of a drug or
# device, approval as a topic, a template line not filled in, and ethics as
# what the participants judged or read ("how ethical the company was", "they
# were reminded of the code of conduct", "staff are expected to ...")
.es_not <- paste0(
  r"---(\beditorial\s+(?:board|committee)|\bcommittee\s+(?:on|for)\s+publication\s+ethics\b|\bpublication\s+ethics\s+(?:statement|polic)|(?-i:\bCOPE\b)|\b(?:FDA|EMA|USDA|EPA|MHRA)[- ]?(?:approved|cleared|approval)\b|\bapproved\s+(?:by\s+)?(?:the\s+)?(?:U\.?S\.?\s+)?(?:FDA|EMA|food\s+and\s+drug)|marketing\s+authori[sz]ation)---",
  r"---(|\bauthors?\b[^.]{0,80}\bapproved\b[^.]{0,60}\b(?:manuscript|version|article|submission|publication)|\bapprov(?:ed|e|al\s+of)\b[^.]{0,40}\b(?:final\s+(?:version|draft|manuscript|article)|the\s+manuscript|the\s+article|version\s+to\s+be|(?:the\s+)?publication)\b)---",
  r"---(|\b(?:social|parental|peer|need\s+for|gain|job|public)\s+approval\b|\bapproval\s+(?:ratings?|motiv\w*|voting)\b|\bwork\s+ethic\b|\bcreative\s?commons\b|\bcreativecom|\bcc[- ]by|\b(?:MIT|GPL|apache|BSD)\W+licen|\bopen\s+access\s+licen|\bdata\s+curation\s*\(|\bapproval\b[^.]{0,60}\bto\s+(?:publish|disseminate))---",
  r"---(|^\W*(?:ethic\w*\s+(?:approval|statement|declaration)s?|ethics)(?:\s+and\s+(?:informed\s+)?consent(?:\s+to\s+participate)?)?\W*$)---",
  r"---(|\[\s*(?:add|insert)\b[^\]]*(?:ethic|approv|irb|committee|board))---",
  r"---(|\b(?:how|more|less|very|perceived\s+as|rated\s+as)\s+(?:(?:im)?moral\s+(?:and|or)\s+)?(?:un)?ethical\b(?!\s+(?:approv|review|guideline|standard|committee|board|principle|rule))|\b(?:moral|fair|honest|trustworthy|responsible|acceptable),\s+(?:and\s+|or\s+)?(?:un)?ethical\b,?)---",
  r"---(|\b(?:remind\w*|read|sign(?:ed|ing)|shown|violat\w+)\b[^.]{0,40}\bcode\s+of\s+(?:conduct|ethics|honou?r)\b|\b(?:staff|employees|members|everyone|participants)\b[^.]{0,40}\b(?:are|were)\s+expected\s+to\b[^.]{0,120}\bethical\s+standards\b)---"
)

# committees or approval in general, in a text that discusses ethics review
# ("the proposal must also be submitted to ethics committees")
.es_general <- r"---(\b(?:can|may|might|must|should|would|could|sometimes|often)\b[^.]{0,100}\b(?:ethic\w*\s+(?:committees|boards)|review\s+boards)\b|\b(?:ethic\w*\s+(?:committees|boards)|review\s+boards)\b[^.]{0,60}\b(?:can|may|might|must|should|would|could|sometimes|often)\b|\b(?:getting|obtaining|seeking)\s+ethic\w*\s+approval\s+(?:\w+\s+)?(?:takes?|is|can|may)\b|\bpre-ethic\w*\s+approval\b)---"
.es_done <- r"---(\b(?:was|were|has\s+been|have\s+been|had\s+been)\s+(?:\w+\s+)?(?:approved|reviewed|obtained|granted|given|received|cleared|waived|exempt\w*|conducted|performed|carried)\b|\bapproved\s+by\b|\d{3,})---"

# under a heading about ethics ("Ethics approval and consent to participate"),
# but not one about the ethics of publishing or about consent to publish
.es_header <- r"---(^(?!.*\bpublication\b).*(\bethic|\bIRB\b|institutional\s+review|animal\s+welfare|human\s+subjects|declaration\s+of\s+helsinki))---"
.es_under_header <- list(
  not_needed = r"---(^\W*(?:not\s+applicable|n\s?/\s?a|not\s+required|not\s+needed)\b|\b(?:not|no|n't)\b[^.]{0,60}\b(?:required|needed|necessary|applicable|relevant)\b|\bwaived\b|\bexempt)---",
  approval = r"---(\bapprov(?:ed|al)\b[^.]{0,120}\b(?:by|from|of|number|no)\b|\bwas\s+(?:reviewed|cleared)\b)---",
  permit = r"---(\b(?:permissions?|permits?|licen[cs]es?|authori[sz]ation|authori[sz]ed)\b[^.]{0,120}\b(?:obtained|granted|received|given|issued|by|from|under)\b)---"
)

#' Which sentences are an ethics statement
#'
#' @param text the sentences
#' @param header the heading each sentence stands under, if known. Under a
#'   heading about ethics, short sentences count too: "Not applicable.", "This
#'   study was approved by MIT."
#' @returns the kind of each sentence: "approval", "not_needed", "permit" or
#'   "rules" (see the comments at the top of `R/ethics-statements.R`), or NA
#'   when it is no statement
#' @keywords internal
#' @noRd
.ethics_kind <- function(text, header = NULL) {
  kind <- rep(NA_character_, length(text))
  # nearly all sentences hold none of these words: a quick first look
  look <- which(.ds_has("ethic|ethik|thique|tic[oa]\\b|ethisch|review|IRB|IEC|REC|REB|ERB|DEC|METC|CPP|CEEA|IvD|TVK|CEP|NRES|JEPeM|IACUC|AWERB|CUC|committee|board|animal|dierexp|dierenw|tiers|tierv|exempt|human|protection|approv|authori[sz]|licen[cs]|permi|clearance|sanctioned|helsinki|belmont|2010/63|86/609|home\\s+office|care\\s+and\\s+use|code\\s+of", text))
  # converted papers can hold a whole page of credits and thanks as one
  # sentence: there each sentence is judged on its own
  long <- look[nchar(text[look]) > 600]
  look <- setdiff(look, long)
  look <- look[!.ds_has(.es_not, text[look])]
  look <- look[!(.ds_has(.es_general, text[look]) & !.ds_has(.es_done, text[look]))]
  for (k in c("not_needed", "approval", "permit", "rules")) {
    open <- look[is.na(kind[look])]
    if (!length(open)) next
    hit <- .ds_has(paste(.es_patterns[[k]], collapse = "|"), text[open])
    if (k == "approval") hit[hit] <- .ds_has(.es_act, text[open[hit]])
    if (!is.null(.es_patterns_study[[k]])) {
      rest <- which(!hit)
      rest <- rest[.ds_has(.es_study, text[open[rest]])]
      hit[rest] <- .ds_has(.es_patterns_study[[k]], text[open[rest]])
    }
    kind[open[hit]] <- k
  }
  if (length(long)) {
    parts <- strsplit(as.character(text[long]), "(?<=[.;?!])\\s+(?=[A-Z])", perl = TRUE)
    parts <- lapply(parts, \(x) unlist(lapply(x, \(s) if (nchar(s) > 600) substring(s, seq(1, nchar(s), 500), seq(1, nchar(s), 500) + 599) else s)))
    part_kind <- match(.ethics_kind(unlist(parts)), .es_kinds)
    best <- tapply(part_kind, rep(seq_along(long), lengths(parts)), \(x) if (all(is.na(x))) NA else min(x, na.rm = TRUE))
    kind[long] <- .es_kinds[as.integer(best)]
  }
  if (!is.null(header)) {
    open <- which(is.na(kind) & .ds_has(.es_header, header))
    # "parental consent was not required" says nothing about approval
    consent <- .ds_has("consent", text[open]) & !.ds_has("ethic|approv|review|IRB|permission", text[open])
    open <- open[!.ds_has(.es_not, text[open]) & !consent]
    for (k in names(.es_under_header)) {
      hit <- is.na(kind[open]) & .ds_has(.es_under_header[[k]], text[open])
      kind[open[hit]] <- k
    }
  }
  kind
}
