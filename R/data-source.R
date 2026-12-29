# Where did a paper's data come from? (#695, point 18)
#
# ethics_check asks for an ethics statement when the authors collected data
# from people or animals themselves (now or in an earlier study of their own),
# or analyse records about individual people that they obtained for this
# study. It does not ask for one when the paper has no data about people
# (a review, simulation, commentary, theory, tutorial, coding of published
# papers, or figures about groups), or analyses an open resource that any
# researcher can use (UK Biobank, NHANES, a dataset another team shared).
# .data_source() sorts each paper into one of these by weighing signs in
# its text, and in the results of other modules when they ran first.
#
# How the rule was made: 954 PsyArXiv and medRxiv preprints were labelled
# from extracts by language-model readers following these definitions, and
# the existing-data papers were labelled again as open resource or obtained
# records. The rule was written on 755 of them in rounds, each round's change
# stated as a principle first and then tested on papers it had not seen; the
# last 199 were labelled after the rule was fixed and used once. On those 199
# the rule decided right whether a statement is needed for 86.9% (the earlier
# live-data search: 83.4%); on the 150 Meta-Psychology papers with hand labels
# of new data from people, wrong red results went from 34 to 8.
#
# In December 2026 the rule was revised on journal articles, which it had not been
# made for: it took papers about companies, plants, insects or old books for
# studies with people. The revision used 5,327 articles from 34 collections (most
# with the ethics statement the publisher lists apart from the text as a label,
# hidden from the rule) and 1,500 articles that language-model readers read
# (title, abstract, method and every sentence with a word about ethics).
# The rule was then fixed and used once on 2,100 articles drawn at random from
# all 51,081, which nobody had looked at, and which were read in the same way.
# In the 2,013 that are in English:
# - of 1,331 articles with the authors' own data or obtained records, 1,264 (95%)
#   were judged to need a statement (the earlier rule: 1,148, 86%);
# - of 672 other articles, 549 (82%) were judged to need none (earlier: 355, 53%);
# - of 535 articles reported as lacking a statement, 472 (88%, 95% CI 85 to 91)
#   lacked one (earlier: 463 of 728, 64%);
# - of 498 articles that lacked one, 472 (95%, 95% CI 92 to 96) were reported.
# Of these, 210 were read twice, and the readings differed on one. As both
# readers were the same language model, this does not show that they were right.
# The 87 articles in other languages were judged badly (22 of 520 missing
# statements were in these), so the rule no longer judges them. That, and
# repairs for causes of error that several of the 2,100 articles shared (museum
# specimens, more open resources), were made after the test and have not been
# measured on new articles.
#
# What the signs mean:
#
# - own collection: consent given, people recruited, paid or sent through a
#   recruitment platform, a sample description (mean age, % women), what the
#   participants did, interviews or focus groups, animals housed, and a
#   "Participants" or "Procedure" heading. Each counts only in a sentence that
#   is not about someone else's study (a citation, the studies a review
#   included, a named cohort or survey without "we" or "our") and not in the
#   future tense (a protocol, counted separately). "Data were collected", a
#   power analysis and participant columns in the authors' own deposit name no
#   people, and only add to these. A sign counts only in a sentence that names
#   people or animals with a backbone (or octopuses and squid), or that stands
#   under a heading about participants: samples, plants and companies are also
#   "recruited", "aged" or "surveyed". Not in the acknowledgements, the author
#   contributions or the funding, and not about helpers who coded the data.
# - other living things: a paper about insects, plants, microbes or cell lines
#   also writes of "adults", "females" and "animals"; there only words that nobody
#   uses for those count as people or animals.
# - how often the paper names people: a paper that hardly names participants or
#   patients is about something else; one that names them throughout its method
#   is a study with them.
# - paper type, named in the title or abstract, or declared by the publisher
#   (`info$article_type`: "editorial", "review-article"): review or meta-analysis,
#   tutorial or software, simulation study, commentary. Such a paper needs
#   more own-collection signs before it counts as collecting data: a review
#   at least three, one of them in the first person; the others at least two,
#   one of them consent, recruitment or payment. The same words in the body
#   only (a search strategy, "1,000 simulations", a theorem, coded articles)
#   decide only when the other evidence is thin.
# - existing data: secondary analysis, reanalysis, data obtained from, a
#   registry, health records, retrospective study, a named study, survey or
#   cohort ("the HUNT study"), the authors' earlier study ("data from our
#   previous study"), or a statement that nobody was recruited.
# - open resource: a well-known open resource named in the title, the
#   abstract or a part about the data or method, or three times anywhere
#   (.ds_open_resources); or "publicly available", "public-use", "freely
#   available" there. Not when that is said of software, or of the data the
#   authors share themselves; and it does not decide for a paper whose own
#   participants gave consent (#991).
# - obtained records: hospital or clinic records, "this study was approved",
#   a waiver of consent, data that cannot be shared.
# - no data about people: figures about groups or things ("country-level",
#   "aggregate data", surveillance data, language models tested) without
#   records of individuals, or the paper's statement that it has no data.
#
# The rule answers "uncertain" when the signs do not decide, "other language"
# for an article that is not in English, as the signs are English words, and
# "no text" for a paper without text. (The evaluation left out 185 preprints whose
# report page held one line of at most 80 characters instead of the text.)

# months and seasons followed by a year are dates, not citations
.ds_months <- "January|February|March|April|May|June|July|August|September|October|November|December|Spring|Summer|Autumn|Fall|Winter"

# the signs that the authors collected data from people or animals; each but
# `generic` names people or animals
.ds_kinds <- list(
  consent = r"---(\b(gave|give|provided|obtained|signed)\s+(their\s+)?(written|verbal|oral|electronic|online|digital)?\s*(and\s+\w+\s+)?(informed\s+)?(consent|assent)|consent\s+(was|were)\s+obtained|\bconsenting\s+(\w+\s+)?(patients|adults|donors|volunteers|participants|parents)|\b(with|after|following)\s+(the\s+|their\s+)?(prior\s+)?(written\s+)?informed\s+consent\b|\bverbal\s+consent\b)---",
  recruit = r"---(\b(were|was|been)\s+recruited\b|\brecruited\s+(via|through|from|using|on)\b|\brecruitment\s+(took place|was|occurred)|\bwe\s+(recruited|enrolled)\b)---",
  pay = paste0(r"---((?-i:\bProlific\b)|\bm-?turk\b|mechanical turk|(?-i:\bS(ona|ONA)\b)|cloudresearch|course credits?|\b(were|was)\s+(paid|compensated|reimbursed)\b|\bmonetary\s+compensation|gift\s+(cards?|vouchers?)|\bhonorarium\b|received\s+[$)---",
               "\u00a3\u20ac", r"---(]\s?\d)---"),
  sample = r"---(\bM\s?age\b|\bmean\s+age\b|\bage\s+range\b|\baged\s+(between\s+)?\d|\b\d+(\.\d+)?\s?%\s+(were\s+)?(female|women|male|men)\b|\(\s?\d+\s+(female|women|males?|men)\b|\b\d+\s+(women|men|females|males)\s+(and|,))---",
  procedure = r"---(\b(participants|subjects|patients|volunteers|respondents|children|students|adults)\s+(\w+ly\s+)?(completed|performed|viewed|rated|listened|took\s+part|participated|were\s+(\w+\s+)?(asked|instructed|presented|shown|randomly|randomi[sz]ed|told|seated|tested|habituated|familiari[sz]ed|invited|trained|informed))|\b(participants|subjects|respondents|volunteers|players)\s+(\w+ly\s+)?(decided|chose|earned|received|played|answered|read|saw|heard|judged|indicated|responded|reported|learned|filled|pressed|gave|provided|were\s+(\w+\s+)?(paired|matched|assigned|exposed|required|given|recorded|measured|assessed|scanned|fitted))\b|\bwe\s+(tested|recruited|asked|invited)\s+([\w-]+\s+){0,4}(participants|adults|infants|children|speakers|students|patients|volunteers)|\bwere\s+randomly\s+(assigned|allocated|divided))---",
  generic = r"---(\b(data|responses)\s+(were|was)\s+collected\b|\bwe\s+(collected|tested|measured)\b|\bdata\s+collection\s+(took\s+place|was\s+(conducted|carried|completed)|began|started|lasted)|\bwere\s+excluded\s+(from|because|due))---",
  interview = r"---(semi-?structured\s+interviews?|focus\s+groups?\s+(were|was)|\binterviews\s+(were|lasted)|\bwe\s+(surveyed|interviewed)\b)---",
  animal = r"---(\bwere\s+(\w+\s+){0,2}(housed|bred|reared|caught|trapped|netted|ringed|banded|tagged|collared|weighed|an(a)?esthe\w+|sedated|euthani[sz]ed|sacrificed|killed|perfused|darted|immobili[sz]ed|immuni[sz]ed|hatched|electrofished|trawled|noosed|radio-?tagged|radio-?collared)\b|\bwe\s+(\w+\s+){0,2}(housed|captured|caught|trapped|ringed|banded|tagged|collared|an(a)?esthe\w+|euthani[sz]ed|sacrificed|injected|implanted)\b|\bhoused\s+(in|under|individually|singly)|\beuthanasia\b|\bear[- ]?tag\w*|\bmarked\s+with\s+([\w-]+\s+){0,3}(tags?|rings?|bands?|transponders?)|\bmist[- ]?nets?\b|\belectro-?fish(ed|ing)\b|\btrawl(ed|ing)\b|\bhand-?caught\b|\b(caught|captured)\s+(by\s+hand|with\s+(a\s+)?(\w+\s+)?(nets?|traps?|noose))|\bseine\s+net\w*|\blive-?trap\w*|\bplayback\s+(experiments?|trials?|sessions?)|\b(transmitters?|collars?|loggers?|geolocators?|(PIT|satellite|radio|GPS)[- ]?tags?)\s+(were|was)\s+(\w+\s+){0,2}(implanted|attached|fitted|deployed|inserted|glued)|\bblood\s+samples?\s+(were|was)\b|\bC57BL|\b(wild-?type|transgenic|knock-?out)\s+(mice|rats|animals))---",
  survey = r"---(\b(questionnaires?|surveys?|scales)\s+(\w+\s+){0,3}(was|were|has\s+been|have\s+been)\s+(\w+\s+){0,2}(distributed|sent|administered|handed|collected|completed|returned|filled|conducted|issued|posted|mailed|carried\s+out|recovered|given)|\b(distributed|administered|collected|sent|issued|recovered|obtained|received|returned)\s+(\w+\s+){0,3}(questionnaires|surveys)\b|\bvalid\s+(questionnaires|responses|samples|surveys)|\b(questionnaire|online|web-based|telephone|paper|cross-sectional|field)\s+survey\s+(was|of|among|with)\b|\bwe\s+(\w+\s+){0,2}(conducted|administered|ran|carried\s+out|distributed)\s+(a|an|the|two|three|our)?\s*(\w+[\s-]+){0,3}(survey|questionnaire)|\bresponse\s+rate\s+(was|of)|\bconvenience\s+sampl|\bsnowball\s+sampl|\bself-(administered|report)\s+(questionnaire|survey|measures?|scales?)\b|\bfilled\s+(in|out)\s+(\w+\s+){0,3}questionnaire)---",
  specimen = r"---(\b(blood|serum|plasma|urine|saliva|salivary|tissue|biops\w+|tumou?r|stool|f(a)?ecal|skin|plaque|sputum|swabs?|semen|hair|milk|cord|bone\s+marrow|teeth|tooth|molars|premolars)\s*(samples?|specimens?|tissues?)?\s+(were|was)\s+(\w+\s+){0,2}(collected|obtained|taken|drawn|sampled|extracted|harvested|acquired)\b|\b(blood|serum|plasma|urine|saliva|tissue|tumou?r|stool|f(a)?ecal|sputum)\s+(samples?|specimens?)\s+(were\s+)?collected\s+(between|from|during|in|at)\b|\b(teeth|molars|premolars|incisors|canines)\b[^.;]{0,40}\bextracted\s+(for|due|because|from|during)\b|\bextracted\s+(human\s+)?(\w+\s+){0,2}(teeth|molars|premolars|incisors|canines)\b|\b(isolated|obtained|derived|harvested|extracted|collected)\s+from\s+(\w+\s+){0,8}(teeth|molars|premolars|patients|donors)\b|\b(samples|specimens|tissues|cells)\s+(were\s+)?(\w+\s+){0,3}from\s+(\w+\s+){0,4}(patients|donors|volunteers|participants|children|women))---"
)
# the kinds that name people or animals, as the rule counts them
.ds_people_kinds <- c("consent", "recruit", "pay", "sample", "procedure", "interview", "animal", "survey", "specimen")
# said of animals, but also of images, cells and data: only with the animals as
# the subject ("the dogs were kept")
.ds_animal_verbs <- r"---([^.;,(]{0,50}\bwere\s+(\w+\s+){0,2}(kept|maintained|trained|tested|purchased|obtained|captured|injected|dissected|bled|implanted|fitted|equipped|observed\s+in\s+captivity)\b)---"
# data that others collected, or remains from long ago
.ds_not_specimen <- r"---(\b(data\s?sets?|databases?|corpus|archaeolog\w*|fossils?|museums?|excavat\w*|collagen|images?|proteins?|knock-?out\s+mice\s+(are|show|exhibit|display))\b)---"
.ds_museum <- r"---(\b(museums?|herbari(um|a)|(study\s+)?skins|fossils?|archaeolog\w*)\b)---"
# signs that stand on their own; the others need a word for people or animals
.ds_not_consent <- r"---(\b(all\s+)?(the\s+)?(co-?)?authors?\b[^.]{0,60}\bconsent|consent\s+(for|to)\s+(publi|the\s+publi))---"

# words for people, and for animals with a backbone (work with insects and most
# other invertebrates needs no approval). "Recruited", "aged", "surveyed",
# "randomly assigned" and "housed" are also said of proteins, sites, plants,
# plots and paintings, so a sign counts only in a sentence that has one of
# these, or that stands under a heading about participants ("They were paid")
.ds_human <- r"---(\b(participants?|respondents?|interviewees?|informants?|volunteers?|subjects|observers?|listeners|raters|patients?|clients|children|child|infants?|toddlers|babies|newborns|neonates|kindergart\w+|preschool\w*|pupils|students?|undergraduates?|adolescents?|teenagers|youths?|adults?|elderly|women|woman|men|man|girls?|boys?|females?|males?|mothers?|fathers?|parents?|caregivers?|couples?|dyads|twins|siblings|spouses|people|persons?|individuals|humans?|volunteered|workers|m-?turkers|turkers|employees|managers|teachers|nurses|physicians|dentists|clinicians|doctors|athletes|players|runners|soldiers|users|consumers|customers|citizens|residents|villagers|farmers|households|famil(y|ies)|native\s+speakers|speakers|bilinguals|\d+-year-olds?|M\s?age|controls|survivors|migrants|refugees|voters|gamers|musicians|experts)\b)---"
.ds_vertebrate <- r"---(\b(mice|mouse|rats?|rodents?|voles?|squirrels?|hamsters?|guinea\s+pigs?|gerbils?|ferrets?|rabbits?|hares?|monkeys?|macaques?|rhesus|marmosets?|baboons?|lemurs?|chimpanzees?|bonobos?|gorillas?|orang-?utans?|apes|primates|dogs?|pupp(y|ies)|wolves|wolf|cats?|horses?|cattle|cows?|calves|sheep|lambs?|goats?|pigs?|piglets?|deer|elk|bears?|bats?|seals?|dolphins?|whales?|elephants?|birds?|chicks?|chickens?|hens?|pigeons?|finch(es)?|songbirds?|sparrows?|tits?|warblers?|crows?|ravens?|jays?|parrots?|owls?|eagles?|penguins?|gulls?|ducks?|geese|nestlings?|fledglings?|fish(es)?|zebrafish|salmon|trout|sticklebacks?|guppies|sharks?|frogs?|toads?|tadpoles?|salamanders?|xenopus|amphibians?|lizards?|geckos?|snakes?|turtles?|tortoises?|reptiles?|mammals?|vertebrates?|fox(es)?|lynx(es)?|otters?|badgers?|beavers?|raccoons?|boars?|moose|bison|reindeer|caribou|alpacas?|llamas?|camels?|donkeys?|livestock|ungulates?|carnivores?|hyenas?|meerkats?|lions?|tigers?|leopards?|kangaroos?|wallab(y|ies)|possums?|marsupials?|shrews?|hedgehogs?|marmots?|chipmunks?|hawks?|falcons?|kestrels?|vultures?|swans?|quails?|starlings?|magpies?|cockatoos?|corvids?|passerines?|seabirds?|shorebirds?|waterfowl|raptors?|hatchlings?|alligators?|crocodiles?|iguanas?|skinks?|newts?|eels?|minnows?|cichlids?|lampreys?|herring|tuna|carp|octopus(es)?|cuttlefish|animals?)\b)---"
# the same without the words also used for other animals
.ds_species <- sub("|animals?", "", .ds_vertebrate, fixed = TRUE)
# "goat anti-mouse antibody" names a reagent
.ds_reagent <- r"---(\banti-?(mouse|rabbit|rat|goat|human|donkey|chicken|sheep)|\bantibod|\b(polyclonal|monoclonal)\b|\b(bovine|horse|goat)\s+serum)---"
# other living things: a paper about these also writes of "animals", "adults",
# "females" and "individuals"
.ds_other_life <- r"---(\b(insects?|arthropods?|invertebrates?|drosophila|fruit\s?fl(y|ies)|fl(y|ies)|mosquito(es)?|beetles?|weevils?|ants?|(honey|bumble)?\s?bees?|bumblebees?|honeybees?|wasps?|termites?|butterfl(y|ies)|moths?|caterpillars?|aphids?|crickets?|grasshoppers?|locusts?|cockroach(es)?|dragonfl(y|ies)|larvae|spiders?|spiderlings|mites?|ticks?|crabs?|crayfish|lobsters?|shrimps?|daphnia|copepods?|barnacles?|snails?|slugs?|mussels?|oysters?|clams?|molluscs?|corals?|sponges?|jellyfish|hydra|anemones?|urchins?|starfish|sea\s+cucumbers?|nematodes?|c\.\s?elegans|elegans|worms?|earthworms?|planarians?|plants?|seedlings?|trees?|shrubs?|grasses|leaves|crops?|arabidopsis|fung(i|us)|mycorrhiza\w*|yeasts?|cerevisiae|bacteri(a|um|al)|coli|microb\w+|virus(es)?|phages?|plankton|phytoplankton|zooplankton|algae?|cell\s+lines?|HeLa|HEK\s?293\w*|organoids?)\b)---"
# people as the unit of a study, which papers about companies, texts, regions
# or plants hardly name
.ds_unit <- r"---(\b(participants?|respondents?|interviewees?|informants?|volunteers?|subjects|patients?|undergraduates?|infants?|toddlers|preschoolers|\d+-year-olds?|years\s+(old|of\s+age)|M\s?age|mean\s+age|observers|listeners|M-?Turk\w*)\b)---"
# people who helped with the work, not the people studied
.ds_helpers <- r"---(\b(coders?|annotators?|research\s+assistants?|(were|was)\s+(recruited|hired)\s+(and\s+trained|to\s+(code|label|annotate|transcribe))|trained\s+(in|on|to)\s+(the\s+)?(\w+\s+)?(cod(e|ing)|label+ing|annotat\w+))\b)---"
# parts that say who did the work or who is thanked, not how
.ds_head_credit <- r"---(acknowledg|contribut|conflict|competing|disclosure|funding|availab|supplement|publisher|consent\s+for\s+publication|abbreviations)---"

.ds_future <- r"---(\bwill\s+be\s+(recruited|collected|enrolled|invited|asked|randomi[sz]ed|conducted|obtained)|\bwe\s+will\s+(recruit|collect|enrol|invite|conduct|obtain)|\bparticipants\s+will\b|\bplanned\s+sample\s+size)---"
.ds_first <- r"---(\b(we|our)\b)---"
# such a sentence can also be about people the authors recruited ("as in
# Jones et al. (2010), subjects were recruited online, although our sample was
# larger")
.ds_ours <- r"---(\bour\s+(own\s+)?(sample|participants|subjects|respondents|patients)\b|\bwe\s+(also\s+)?recruited\b)---"
# a sentence about other people's study (matched with case): an author and
# year, "et al.", a numbered reference, the studies a review included, a
# meta-analysis, or the original study of a secondary analysis
.ds_others <- paste0(
  r"---(\b(?!(?:)---", .ds_months, r"---()\b)[A-Z][a-z]+(\s+et\s+al\.?|\s+(and|&)\s+[A-Z][a-z]+)?(,\s*|\s*\()(19|20)\d{2}[a-z]?\s*[),;])---",
  r"---(|\bet\s+al\.?[,\s]|\[\d+(\s*[,)---", "\u2013", r"---(-]\s*\d+)*\])---",
  r"---(|\b(?i:included|eligible|selected|primary|original|individual|reviewed|pooled)\s+(\w+\s+){0,2}(?i:studies|trials|articles|papers|reports|publications|samples|cohorts)\b)---",
  r"---(|\b(?i:studies|trials|articles|papers|reports|publications|cohorts)\s+(\w+\s+){0,6}(?i:enrolled|included|comprising|comprised|involving|recruited|reported)\b)---",
  r"---(|(?i:\bmeta-?analy)|(?i:\b(in|of|by|from)\s+the\s+(original|parent|primary|main)\s+(study|trial|survey|cohort|authors)))---"
)
# figures about groups or things, not about individual people
.ds_aggregate <- r"---(\baggregated?\s+(data|statistics|counts|rates|estimates|level|figures)|\b(country|national|state|county|city|regional|province|provincial|firm|website|tract|area|district)-level\s+(\w+\s+){0,2}(data|variables?|statistics|rates?|figures|estimates|panel|dataset|indicators?|analys[ie]s|counts|observations)\b|\bno\s+individual-level|\bsurveillance\s+data|\bmortality\s+(database|statistics|data)\b|global\s+burden\s+of\s+disease|\bgoogle\s+trends\b|\blanguage\s+models?\s+(were|was)\s+(tested|evaluated|prompted|queried))---"
# the paper says itself that it has no data from people
.ds_no_data <- r"---(\bno\s+(new\s+|primary\s+|original\s+)?(data|datasets?)\s+(were|was)\s+(collected|generated|created|gathered|analy[sz]ed)(?!\s+(in|on|from|at|during|for)\s+(?!(this|the\s+(present|current))\b))|\bno\s+(human\s+)?(participants|subjects)\s+(were|was)\s+(recruited|involved|tested)|\b(did|does)\s+not\s+involve\s+(any\s+)?(human|participants|new\s+data)|\bthis\s+(paper|article|manuscript)\s+is\s+(a\s+)?(purely\s+)?(theor|conceptual)|\bdata\s+sharing\s+(is\s+)?not\s+applicable)---"
# the authors' own earlier data
.ds_earlier <- r"---(\bdata\s+(were|was)\s+(collected|drawn|taken)\s+(as\s+part\s+of|from)\s+(a|an|the|our)\s+(larger|ongoing|broader|previous|earlier|prior|parent)\b|\bpreviously\s+(published|reported|described|collected)\s+(data|dataset|sample|cohort)|\bas\s+part\s+of\s+(a|an|the)\s+(larger|ongoing|broader)\s+(study|project|trial)|\bbaseline\s+data\s+(from|of)\b|\bsecondary\s+analysis\s+of\s+(our|a|the)\s+(\w+\s+){0,3}(trial|study)|\bdata\s+from\s+(our|a)\s+(previous|earlier|prior)\s+(study|trial))---"
# existing data about people: wording that names the source of the data
.ds_existing <- r"---(secondary\s+(data\s+)?analys|\bre-?analy[sz]|publicly\s+available\s+(data|dataset)|\bopen\s+data\s?set|archival\s+data|existing\s+(data|dataset)|\bdata\s+(were|was)\s+(obtained|drawn|taken|retrieved|downloaded|extracted|sourced)\s+from|\bwe\s+(used|analy[sz]ed|leveraged)\s+data\s+from|\b(data|participants|patients|records|samples)\s+from\s+the\s+[^.;]{0,60}(registry|biobank|cohort|survey|database|study)\b|\b(using|from)\s+(electronic\s+)?(health|medical)\s+records|\bretrospective(ly)?\s+(cohort|study|analysis|review|chart|observational|identified|collected|reviewed)|\bchart\s+review)---"
# a named dataset (matched with case): a proper name ending in Study, Survey,
# Cohort, Biobank, Registry, Initiative or Consortium, or an abbreviation of
# four or more capitals followed by study, cohort, participants or data
.ds_named_stop <- r"---((?:In|As|For|A|An|The|This|That|Our|Each|Both|Simulation|Pilot|Present|Current|Qualitative|Quantitative|Longitudinal|Cross-Sectional|Cross-sectional|Observational|Prospective|Retrospective|Experimental|Main|First|Second|Third|Replication|Validation|Online|SoSci|Case|Cohort|Feasibility|Original|Previous|Future|Follow-up|Mixed-Methods|Preregistered|Registered|Empirical|Field|Lab|Laboratory|Supplementary|Study|Experiment|Survey|Sample|Discovery|Replication|Exploratory|Confirmatory|National|Web|Internet|Delphi)\b)---"
.ds_named <- paste0(
  r"---(\b(?!)---", .ds_named_stop, r"---()[A-Z][A-Za-z/&-]*(?:\s+(?:of|and|for|the|in|on)|\s+(?!)---", .ds_named_stop,
  r"---()[A-Z0-9][A-Za-z0-9/&-]*){0,7}\s+(?:Study|Survey|Cohort|Biobank|Registry|Initiative|Consortium)\b)---",
  r"---(|\b(?!(?:COVID|ADHD|PTSD|SARS|AIDS|STEM|LGBT\w*|ANOVA|GWAS|WEIRD|BOLD|NIRS|RNA\w*|MMSE|OSF|APA)\b)[A-Z]{4,}[A-Za-z0-9/-]*\s+(?:study|cohort|release|wave|participants|data|dataset)\b)---"
)
# a heading about the data or the method
.ds_head_source <- r"---(method|data|sample|participant|cohort|population|design|setting|subjects)---"
# an open resource
.ds_public <- r"---(publicly\s+(available|accessible)|public(ly)?[- ]use\b|open[- ]access\s+(data|dataset|database|resource)|(freely|openly)\s+(available|accessible)|available\s+(to|for)\s+(all\s+)?(bona\s+fide\s+|qualified\s+|approved\s+|registered\s+)?researchers|(downloaded|obtained|accessed|retrieved)\s+from\s+(https?://|the\s+[\w-]+\s+(website|repository|portal))|\bno\s+(additional\s+|further\s+|separate\s+)?(ethic\w*|irb|institutional)\s+(approval|review)\s+(was|is)\s+(required|needed|necessary)|\bexempt(ed)?\s+from\b|\bopen\s+(data|dataset|resource)\b)---"
# not such a resource: data that cannot be shared, or that the authors share
.ds_not_public <- r"---(\b(not|n't|cannot|never|unable|permission)\b[^.]{0,60}\b(public|openly|freely)|\bwe\s+(have\s+)?(made|make|share|deposited)\b|\b(data|datasets?|materials?)\b[^.;]{0,40}\b(support(s|ing)?|underl(ies|ie|ying))\b[^.;]{0,40}\b(findings?|results|conclusions?|stud(y|ies)|article|paper|manuscript|work)\b)---"
# software that is available, not data: "the publicly available workflow",
# "the code is freely available"
.ds_public_tool <- local({
  open <- r"---((publicly|freely|openly)[\s-]+(available|accessible))---"
  tool <- r"---(\b(?:(soft|middle)ware|code|scripts?|workflows?|pipelines?|packages?|librar(y|ies)|toolbox(es)?|toolkits?|tools?|classifiers?|algorithms?|calculators?|apps?|applications?|web\s?(server|app)s?|plug-?ins?|containers?|(language|foundation|deep\s+learning|machine\s+learning|prediction|predictive|pre-?trained)\s+models?|LLMs?|checkpoints?|weights)\b)---"
  word <- r"---((?:(?!data|cohorts?\b|samples?\b|records?\b|surveys?\b|resources?\b|repositor)[\w().\/-]+[\s,]+))---"
  # (not "available from the website", "available in the package")
  adjective <- sub("(?!", "(?!(from|at|in|via|on|through|for|to|by|under|with)\\b|", word, fixed = TRUE)
  paste0("(", open, "[\\s,]+", adjective, "{0,5}?", tool, "|", tool, "[\\s,]+", word,
         "{0,6}?((is|are|was|were|been|be|made)\\s+)+", open, ")")
})
# records obtained for this study
.ds_records <- r"---((cannot|can\s+not|not)\s+be\s+(shared|made\s+(public|available))|not\s+publicly\s+available|due\s+to\s+(privacy|legal|ethical|confidentiality|data\s+protection)\s+(restrictions|reasons|regulations|concerns)|(hospital|medical\s+cent(er|re)|clinic|health\s+system|health\s+service)\S*\s+(records|database|data)\b|\b(this|the\s+present|the\s+current)\s+study\s+was\s+approved|\bwaiver\s+of\s+(informed\s+)?consent|consent\s+was\s+waived)---"
# records of individual people
.ds_individual <- r"---((?<!no\s)\b(individual|patient|participant|person)-level\s+(data|records)|\b(patients|participants|individuals|adults|children|women|men|respondents)\s+(were|was)\s+(included|identified|eligible|excluded|followed|enrolled)|\bcohort\s+of\s+[\d,]+\s+\w+|\b(health|medical|hospital|clinical)\s+records\s+of\b|\blinked\s+(records|data))---"
# the paper says it recruited or contacted nobody
.ds_no_recruit <- r"---(\bno\s+(individuals?|patients?|participants?|subjects?|persons?|new\s+\w+)\s+(were|was)\s+(recruited|contacted|enrolled|approached))---"
# a named cohort, biobank or data release as the one that recruited
.ds_cohort <- r"---(\b(cohort|biobank|registry|consortium|panel|release\s+\d|longitudinal\s+study|(?-i:[A-Z]{3,})(\s+study)?)\b)---"
# the paper type, named in the title or abstract
.ds_type <- list(
  review = r"---(systematic\s+review|scoping\s+review|meta-?analy|umbrella\s+review|narrative\s+review|\bprisma\b)---",
  literature = r"---(literature\s+review|review\s+of\s+the\s+literature)---",
  commentary = r"---(\bin\s+this\s+(commentary|essay|perspective|opinion|viewpoint|piece|comment)\b|\bthis\s+(commentary|essay|perspective|editorial|viewpoint)\b)---",
  argue = r"---(\b(we|I)\s+argue\b)---",
  simulation = r"---(simulation\s+stud|monte\s+carlo|\bwe\s+simulate|\bsimulated\s+(data|datasets)|\bsimulations\s+(show|showed|reveal|demonstrate|indicate)|\b(mathematical|compartmental|agent-based|transmission|microsimulation|deterministic|stochastic)\s+(transmission\s+)?model|(?<!equation\s)\bmodell?ing\s+study\b)---",
  tutorial = r"---(\btutorial\b|\bprimer\b|\bR\s+package\b|\bintroduc\w+\s+(a|an|the)\s+(new\s+)?(method|tool|package|approach|framework))---",
  protocol = r"---(\bprotocol\b|registered\s+report|stage\s+1)---"
)
.ds_case <- r"---(\bcase\s+(report|series)|\b(a|an\s+unusual|a\s+rare)\s+case\s+of\b|\bin\s+an?\s+([\w-]+\s+){0,3}patient\s+with\b|\bwe\s+(report|present|describe)\s+(a|the|an|two|three)\s+(\w+\s+){0,3}(case|patient)s?\b)---"
.ds_review_title <- r"---(^\W*((a|an|the)\s+)?(\w+\s+){0,2}review\b|\breview\s+of\b|\b(a|an)\s+([\w-]+\s+){0,3}(review|overview)\b|\breview\W*$)---"
.ds_comment_title <- r"---(\bcommentary\b|^\s*(a\s+)?(comment|reply|rejoinder|editorial)\b|(^|[.:?!]\s+)(a\s+)?response\s+to\b|\b(comment\s+on|reply\s+to|rejoinder\s+to)\b|\b(perspective\s+on|viewpoint|manifesto|position\s+(paper|statement)|consensus\s+statement|a\s+call\s+(for|to)|special\s+issue|book\s+review)\b)---"
# the type of the article, as the publisher declares it (`info$article_type`)
.ds_declared <- list(
  comment = r"---(comment|editorial|discussion|letter|book-?\s?review|opinion|perspective|viewpoint|introduction|obituary|news|reply|response)---",
  review = r"---(^review|review-article|systematic|meta-?analy|literature)---"
)
# the same kinds of paper, suggested only by sentences in the body
.ds_body <- list(
  simulation = r"---(simulation\s+stud|monte\s+carlo|\bwe\s+simulated\b|\bsimulated\s+(data|datasets?|samples|participants)|\bdata\s+(were|was)\s+(simulated|generated)|number\s+of\s+(simulations|iterations|replications|repetitions)|\b\d[\d,]*\s+(simulations|simulated|iterations|replications|repetitions)\b|simulation\s+conditions|set\.seed|data[- ]generating)---",
  review = r"---(databases?\s+(were|was)\s+searched|search\s+strateg|\bwe\s+searched\b|search\s+terms|\bprisma\b|inclusion\s+criteria\s+for\s+(studies|articles))---",
  papers = r"---(\b(coded|screened)\b.{0,40}\b(articles|papers|publications|preregistrations|abstracts)\b|\barticles\s+published\s+in\b|\bsample\s+of\s+(articles|papers|publications)\b)---",
  theory = r"---(\btheorem\b|\blemma\b|\bcorollary\b)---"
)
.ds_head_participants <- r"---(^\s*([0-9.]+\s*)?(participants?|subjects|sample|procedures?|apparatus|stimuli|participants\s+and\s+procedures?|recruitment|study\s+population|animals)\s*$)---"
.ds_head_method <- r"---(method|participant|subject|\bpatients?\b|\banimals?\b|\bsamples?\b|procedure|\bdesign\b|material|measure|recruit|study\s+population|data\s+collection|setting|(study|experiment)\s*\d)---"

#' Well-known open resources
#'
#' Names of research resources that any researcher can download or apply
#' for, and that come already de-identified. ethics_check does not ask for an
#' ethics statement for a paper that analyses one of these (see
#' `.data_source()`). The list was written from general knowledge, not from
#' the papers the rule was tested on; add names here.
#'
#' @keywords internal
#' @noRd
.ds_open_resources <- c(
  r"---(\bUK\s+Biobank\b)---", r"---(\bNHANES\b)---", r"---(National\s+Health\s+and\s+Nutrition\s+Examination\s+Survey)---",
  r"---(\bBRFSS\b)---", r"---(Behavioral\s+Risk\s+Factor\s+Surveillance)---", r"---(\bNHIS\b)---",
  r"---(National\s+Health\s+Interview\s+Survey)---", r"---(\bMEPS\b)---", r"---(Medical\s+Expenditure\s+Panel\s+Survey)---",
  r"---(\bNSDUH\b)---", r"---(National\s+Survey\s+on\s+Drug\s+Use)---", r"---(\bYRBSS?\b)---", r"---(Youth\s+Risk\s+Behavior)---",
  r"---(\bAdd\s+Health\b)---", r"---(National\s+Longitudinal\s+(Study|Survey)\s+of\s+(Adolescent|Youth))---", r"---(\bNLSY\d*\b)---",
  r"---(Health\s+and\s+Retirement\s+Study)---", r"---(English\s+Longitudinal\s+Study\s+of\s+Age?ing)---",
  r"---(Survey\s+of\s+Health,?\s+Age?ing\s+and\s+Retirement\s+in\s+Europe)---", r"---(\bCHARLS\b)---", r"---(\bMIDUS\b)---",
  r"---(Midlife\s+in\s+the\s+United\s+States)---", r"---(\bABCD\s+[Ss]tudy)---", r"---(Adolescent\s+Brain\s+Cognitive\s+Development)---",
  r"---(\bAll\s+of\s+Us\b)---", r"---(\bADNI\b)---", r"---(Alzheimer.s\s+Disease\s+Neuroimaging\s+Initiative)---", r"---(\bPPMI\b)---",
  r"---(Parkinson.s\s+Progression\s+Markers)---", r"---(Human\s+Connectome\s+Project)---", r"---(\bOpenNeuro\b)---",
  r"---(\bMIMIC-?(III|IV|CXR)?\b)---", r"---(\beICU\b)---", r"---(\bPhysioNet\b)---", r"---(\bTCGA\b)---", r"---(Cancer\s+Genome\s+Atlas)---",
  r"---(\bGTEx\b)---", r"---(1000\s+Genomes)---", r"---(\bgnomAD\b)---", r"---(Gene\s+Expression\s+Omnibus)---", r"---(\bdbGaP\b)---",
  r"---(\bSEER\s+(database|program|registry|data))---", r"---(Demographic\s+and\s+Health\s+Surveys?)---",
  r"---(Multiple\s+Indicator\s+Cluster\s+Surveys?)---", r"---(World\s+Values\s+Survey)---", r"---(European\s+Social\s+Survey)---",
  r"---(General\s+Social\s+Survey)---", r"---(Understanding\s+Society)---", r"---(\bUKHLS\b)---", r"---(British\s+Household\s+Panel)---",
  r"---(Millennium\s+Cohort\s+Study)---", r"---(British\s+Cohort\s+Study)---", r"---(National\s+Child\s+Development\s+Study)---",
  r"---(British\s+Social\s+Attitudes)---",r"---(Socio-?Economic\s+Panel)---", r"---(\bLISS\s+panel)---", r"---(\bHILDA\b)---",
  r"---(\bPISA\b)---", r"---(\bTIMSS\b)---", r"---(\bPIRLS\b)---", r"---(\bICILS\b)---", r"---(Early\s+Childhood\s+Longitudinal\s+Study)---",
  r"---(Fragile\s+Families)---", r"---(Future\s+of\s+Families)---", r"---(Global\s+Burden\s+of\s+Disease)---", r"---(\bFinnGen\b)---",
  r"---(\bKaggle\b)---", r"---(American\s+Community\s+Survey)---", r"---(Current\s+Population\s+Survey)---", r"---(\bIPUMS\b)---",
  r"---(Eurobarometer)---", r"---(Afrobarometer)---", r"---(American\s+National\s+Election\s+Stud)---",
  r"---(Cooperative\s+(Congressional\s+)?Election\s+Study)---", r"---(Project\s+Implicit)---", r"---(\bCHILDES\b)---",
  r"---(\bTalkBank\b)---", r"---(National\s+Survey\s+of\s+Children.s\s+Health)---", r"---(\bNESARC\b)---",
  r"---(Monitoring\s+the\s+Future)---", r"---(China\s+Family\s+Panel\s+Studies)---", r"---(China\s+Health\s+and\s+Nutrition\s+Survey)---",
  r"---(\bKNHANES\b)---", r"---(Longitudinal\s+Aging\s+Study\s+in\s+India)---", r"---(\bICPSR\b)---", r"---(UK\s+Data\s+Service)---",
  r"---(Human\s+Mortality\s+Database)---", r"---(\bGWAS\s+Catalog\b)---", r"---(\bOpenAlex\b)---",
  r"---(Violence\s+Against\s+Children\s+(and\s+Youth\s+)?Surveys?)---", r"---(\b[Pp]airfam\b)---", r"---(\bCILS4EU\b)---",
  r"---(\bTwinLife\b)---", r"---(Gallup\s+World\s+Poll)---", r"---(\bSOEP\b)---", r"---(\bEVS\b|European\s+Values\s+Study)---",
  r"---(International\s+Social\s+Survey)---", r"---(Latinobar[^ ]metro)---", r"---(\bFAERS\b|Adverse\s+Event\s+Reporting\s+System)---",
  r"---(Household,?\s+Income\s+and\s+Labour\s+Dynamics)---", r"---(German\s+Family\s+Panel)---", r"---(National\s+Educational\s+Panel\s+Study)---"
)

# signs in the results of other modules
.ds_col_id <- r"---(^(participant|subject|subj|ppt|pp|pid|prolific|worker|response|respondent|user)_?(id|nr|no|num|number|code)?$|^(id|sub|ppn|responseid|workerid|prolific_pid)$)---"
.ds_col_sim <- r"---(^(iter|iteration|rep|replication|seed|nsim|n_sim|sim|bias|rmse|mse|coverage|true_\w+|power|type_?1|alpha)(_|\d|$))---"
.ds_file_material <- r"---(\.(qsf|lss|psyexp|psydat|osexp|iqx|jasp|ebs\d?|es\d?)$|jspsych|consent|debrief|questionnaire|survey|stimul|instruction|ethic|irb|information[ _-]?sheet|recruit)---"
.ds_file_sim <- r"---(simulat|\bsim[_-]|_sim\b|monte)---"
.ds_prereg_people <- r"---(participant|recruit|prolific|mturk|respondent|sample\s+of|students|patients|children|adults)---"
.ds_human_concepts <- c("age", "gender", "race", "reaction_time", "likert", "accuracy")

# grepl with perl = TRUE that keeps going when one text cannot be searched
.ds_has <- function(pattern, x, ignore.case = TRUE) {
  if (!length(x)) return(logical(0))
  x[is.na(x)] <- ""
  .search_kept(pattern, x, "sentence", ignore.case = ignore.case, perl = TRUE)
}

# the number of TRUE values per paper, in the order of `ids`
.ds_count <- function(flag, pid, ids) {
  if (!length(flag)) return(stats::setNames(integer(length(ids)), ids))
  n <- tapply(as.integer(flag), factor(pid, levels = ids), sum)
  n[is.na(n)] <- 0L
  stats::setNames(as.integer(n), ids)
}

# a module's table, with every row given a paper_id
.ds_module_table <- function(prev, module, item, ids) {
  x <- prev[[module]][[item]]
  if (!is.data.frame(x) || !nrow(x)) return(NULL)
  if (length(ids) == 1) {
    x$paper_id <- ids
  } else if (!"paper_id" %in% names(x)) {
    return(NULL)
  }
  x$paper_id <- as.character(x$paper_id)
  x
}

# counts from the results of other modules, per paper
.ds_module_signs <- function(prev, ids, paper = NULL) {
  zero <- stats::setNames(integer(length(ids)), ids)
  out <- list(power_n = zero, power_apriori = zero, p_n = zero, test_n = zero,
              dep_earlier_text = zero, dep_others_text = zero, dep_earlier = zero,
              people_cols = zero, id_cols = zero, sim_cols = zero,
              material_files = zero, sim_files = zero, prereg_people = zero)

  pw <- .ds_module_table(prev, "power", "table", ids)
  if (!is.null(pw)) {
    out$power_n <- .ds_count(rep(TRUE, nrow(pw)), pw$paper_id, ids)
    type <- tolower(as.character(pw[["power_type"]] %||% rep(NA, nrow(pw))))
    out$power_apriori <- .ds_count(type %in% c("apriori", "a priori", "a-priori"), pw$paper_id, ids)
  }
  # p-values: from stat_p_exact, or found here when it did not run
  if (!is.null(prev[["stat_p_exact"]])) {
    p <- .ds_module_table(prev, "stat_p_exact", "table", ids)
  } else {
    p <- if (!is.null(paper)) tryCatch(extract_p_values(paper), error = function(e) NULL)
    if (is.data.frame(p) && nrow(p) && length(ids) == 1) p$paper_id <- ids
  }
  if (is.data.frame(p) && nrow(p) && "paper_id" %in% names(p)) {
    out$p_n <- .ds_count(rep(TRUE, nrow(p)), as.character(p$paper_id), ids)
  }
  st <- .ds_module_table(prev, "stat_check", "table", ids)
  if (!is.null(st)) out$test_n <- .ds_count(rep(TRUE, nrow(st)), st$paper_id, ids)

  own <- .ds_module_table(prev, "repo_check", "ownership", ids)
  own_urls <- character(0)
  if (!is.null(own) && all(c("ownership", "repo_url") %in% names(own))) {
    text_src <- (own[["source"]] %||% rep(NA, nrow(own))) %in% "text"
    out$dep_earlier_text <- .ds_count(own$ownership %in% "own_earlier_data" & text_src, own$paper_id, ids)
    out$dep_others_text <- .ds_count(own$ownership %in% "others_data" & text_src, own$paper_id, ids)
    out$dep_earlier <- .ds_count(own$ownership %in% "own_earlier_data", own$paper_id, ids)
    own_urls <- unique(own$repo_url[own$ownership %in% "own_this"])
  }
  files <- .ds_module_table(prev, "repo_check", "table", ids)
  if (!is.null(files) && "repo_url" %in% names(files)) {
    files <- files[files$repo_url %in% own_urls, , drop = FALSE]
    fname <- as.character(files[["file_name"]] %||% rep(NA, nrow(files)))
    fpath <- as.character(files[["file_path"]] %||% rep(NA, nrow(files)))
    fpath[is.na(fpath) | !nzchar(fpath)] <- fname[is.na(fpath) | !nzchar(fpath)]
    out$material_files <- .ds_count(.ds_has(.ds_file_material, fname), files$paper_id, ids)
    out$sim_files <- .ds_count(.ds_has(.ds_file_sim, fpath), files$paper_id, ids)
  }
  cols <- .ds_module_table(prev, "data_check", "table", ids)
  if (!is.null(cols) && "repo_url" %in% names(cols)) {
    cols <- cols[cols$repo_url %in% own_urls, , drop = FALSE]
    concept <- as.character(cols[["concept"]] %||% rep(NA, nrow(cols)))
    concept[is.na(concept)] <- ""
    cname <- as.character(cols[["column_name"]] %||% rep(NA, nrow(cols)))
    out$people_cols <- .ds_count(concept %in% .ds_human_concepts | startsWith(concept, "qualtrics"),
                                 cols$paper_id, ids)
    out$id_cols <- .ds_count(.ds_has(.ds_col_id, cname), cols$paper_id, ids)
    out$sim_cols <- .ds_count(.ds_has(.ds_col_sim, cname), cols$paper_id, ids)
  }
  pre <- .ds_module_table(prev, "prereg_check", "table", ids)
  # only what prereg_check counts as a preregistration: not an Open-Ended
  # Registration the article does not call one (#324)
  if (!is.null(pre) && "counted" %in% names(pre)) pre <- pre[pre$counted %in% TRUE, , drop = FALSE]
  if (!is.null(pre)) {
    keep <- setdiff(names(pre), c("link", "id", "ia_url", "paper_id", "via_project", "counted"))
    txt <- vapply(seq_len(nrow(pre)), \(r) {
      v <- unlist(lapply(pre[r, keep, drop = FALSE], \(x) as.character(unlist(x))))
      paste(v[!is.na(v) & nzchar(v)], collapse = " ")
    }, character(1))
    out$prereg_people <- .ds_count(.ds_has(.ds_prereg_people, txt), pre$paper_id, ids)
  }
  out
}

#' Where the data came from, decided from the counts of the signs
#'
#' @param d the table of counts `.data_source()` makes, one row per paper
#' @returns a table with the class of each paper (`out`), and what it rested on
#' @keywords internal
#' @noRd
.ds_rule <- function(d) {
  nk <- \(suffix, ks = .ds_people_kinds) rowSums(d[, paste0(ks, suffix), drop = FALSE] > 0)
  # a heading such as "Sample" or "Procedure" also stands in papers about
  # companies or plants
  head <- d$head_participants > 0 & (d$unit > 0 | d$vert_src > 0 | d$human_src >= 3)
  people <- nk("_own") + head
  own_n <- people + (d$generic_own > 0) + (d$power_n > 0) + (d$people_cols > 0)
  meth_n <- nk("_meth") + head
  first_n <- nk("_first", c("consent", "recruit", "interview"))
  contact <- d$recruit_own > 0 | d$pay_own > 0 | d$consent_own > 0
  future_n <- nk("_fut")
  results <- d$p_n > 0 | d$test_n > 0
  # (many empirical papers write that they began with a literature review)
  # and a "review" of patient records is no review of studies
  review <- (d$review_ta > 0 | (d$literature_ta > 0 & people < 2)) & !(d$existing_src > 0 & d$individual > 0 & results)
  method <- d$tutorial_ta > 0 | d$simulation_ta > 0
  # ("we argue" is also said in the abstract of an empirical paper)
  comment <- d$comment_title > 0 | d$commentary_ta > 0 | (d$argue_ta > 0 & people == 0 & !results)
  typed <- review | method | comment
  typed_body <- d$review_body >= 2 | d$simulation_body >= 3 | d$theory_body > 0 | d$papers_body > 0
  bare <- d$head_method == 0 & d$consent_own == 0 & d$sample_own == 0 & d$procedure_first == 0 & !results
  # animals handled, in a paper that names them throughout
  handled <- d$animal_own > 0 & d$vert >= 10
  # the own-collection evidence the paper type asks for
  own_ok <- ifelse(review, first_n >= 1 & own_n >= 3,
            ifelse(method | comment, contact & own_n >= 2,
                   people >= 1 & (own_n >= 2 | meth_n >= 1)))
  # a paper that reports an experiment, survey or trial of its own beside its
  # review, simulation or argument: many signs, in the method part
  strong <- meth_n >= 3 | (contact & meth_n >= 2) | (people >= 2 & d$unit_src >= 5) | (people >= 3 & d$unit >= 20)
  # (a review named in the title describes the participants of its studies)
  own_ok <- own_ok | (typed & ((strong & (d$review_title == 0 | first_n >= 1)) | d$interview_meth >= 2 | d$survey_meth >= 2 |
    (d$head_participants > 0 & d$procedure_meth >= 2)))
  out <- rep("uncertain", nrow(d))
  out[typed & !own_ok] <- "none"
  out[!typed & (typed_body | bare) & own_n <= 1 & d$unit_src < 5 & !handled] <- "none"
  out[own_ok] <- "own"
  # existing data: strong signs win unless the authors recruited or paid
  # people themselves; weak signs decide only when nothing else did
  ex_strong <- d$existing_ta > 0 | d$existing_src > 0 | d$no_recruit > 0 | d$dep_others_text > 0 |
    d$named_ta > 0 | d$named_src >= 2 | d$named_head > 0
  ex_weak <- d$existing > 0 | d$earlier > 0 | d$dep_earlier_text > 0
  # (a paper named after an open resource says who that resource recruited)
  own_contact <- (d$recruit_own > 0 & !(d$open_title > 0 & d$recruit_meth == 0)) | d$pay_own > 0 |
    (d$animal_own >= 3 & d$animal_meth > 0)
  out[ex_strong & !own_contact & !typed] <- "existing"
  out[ex_weak & !typed & out == "uncertain"] <- "existing"
  out[ex_weak & !typed & out == "none" & (d$sample_own > 0 | results)] <- "existing"
  # figures about groups or things, or the paper's statement that it has no
  # data, overrule all but the authors' own contact with people
  # (or two of the signs in the method: a study of their own beside the figures)
  agg <- (d$aggregate >= 2 & d$individual == 0 & d$unit < 10 & !(people >= 2 & meth_n >= 2)) | d$no_data > 0
  out[agg & !contact & !strong & d$unit_src < 5 & !(d$survey_own > 0 & people >= 2)] <- "none"
  out[d$aggregate >= 2 & d$individual > 0 & !contact & !typed & out == "none"] <- "existing"
  # the other modules: a preregistration about participants, an a-priori
  # power analysis, participant-number columns or study materials in the
  # authors' own deposit, t- or F-tests, or an earlier deposit of their own
  own_mod <- (d$prereg_people > 0) + (d$power_apriori > 0) + (d$id_cols > 0) + (d$material_files > 0) +
    (d$test_n > 0) + (d$dep_earlier > 0)
  out[out == "existing" & own_mod >= 1 & people >= 1 & d$existing_ta == 0 & d$no_recruit == 0] <- "own"
  out[out == "uncertain" & own_mod >= 1 & people >= 1] <- "own"
  out[out == "uncertain" & own_mod == 0 & (d$sim_cols > 0 | d$sim_files > 0)] <- "none"
  # protocols: collection in the future tense and no results
  out[(future_n >= 1 | d$protocol_ta > 0 & d$future >= 2) & !results & out != "own"] <- "own"
  # open resources and obtained records
  # (named once, it is not the source: "a sample matched to the American
  # Community Survey")
  open <- d$open_title > 0 | (d$open_src > 0 & (d$open_any >= 2 | people == 0 | out == "existing" & d$recruit_own == 0 & d$sample_own == 0)) |
    d$open_any >= 3
  # beside an open resource, the authors' own animals or participants
  own_too <- d$consent_meth > 0 | d$procedure_meth > 0 | d$interview_meth > 0 |
    d$animal_own > 0 | d$specimen_own > 0 | d$survey_meth > 0
  # (unless the resource is named throughout and no sentence says "we": then
  # these say how the resource was made)
  own_too <- own_too & !(d$open_any >= 5 & d$animal_own == 0 & d$specimen_own == 0 &
    first_n == 0 & d$survey_first == 0 & d$procedure_first == 0)
  out[out == "own" & open & !own_contact & !own_too & d$records == 0] <- "open_resource"
  ex <- out == "existing"
  out[ex & d$records > 0] <- "existing_records"
  # a public dataset beside participants who gave consent for this study: the
  # public data do not decide (a well-known resource named throughout does)
  beside <- ex & d$records == 0 & d$public_src > 0 & !open & d$consent_own > 0
  out[beside] <- ifelse(own_ok[beside], "own", "existing_unclear")
  ex <- ex & !beside
  out[ex & d$records == 0 & (d$public_src > 0 | open)] <- "open_resource"
  out[ex & d$records == 0 & !(d$public_src > 0 | open)] <- "existing_unclear"
  # papers about people name them often: existing data in a paper that hardly
  # does are about companies, regions, texts, plants or the weather
  # (not when the method gives the age or sex of a sample, and there are results)
  few <- !(d$sample_meth > 0 & results) & d$n_sent >= 30 & d$unit <= 2 & d$human_src <= 4 & d$individual == 0 & !contact &
    !((d$animal_own > 0 | d$specimen_own > 0) & d$vert >= 5) & d$specimen_own == 0
  out[out == "existing_unclear" & (few | (d$n_sent >= 30 & people == 0 & d$unit <= 3 & d$unit_src == 0)) & d$vert_src < 2] <- "none"
  out[out == "uncertain" & few & people <= 1 & d$vert_src < 2 & d$animal_own == 0] <- "none"
  # animals from a museum: nobody caught them for the study
  out[out %in% c("own", "existing_unclear", "uncertain") & d$museum >= 3 & !contact & d$animal_own == 0 &
        d$unit <= 2 & (d$vert_ta > 0 | d$vert > d$human)] <- "none"
  # and one that names participants or patients throughout its method is a
  # study with them
  out[out == "uncertain" & d$unit >= 6 & d$unit_src >= 3 & !typed &
        (own_n > 0 | results | (d$unit >= 10 & d$unit_src >= 6))] <- "own"
  # animals handled, in a paper that names them throughout
  out[out == "uncertain" & d$animal_own > 0 & d$vert >= 5] <- "own"
  # one sign that they collected data, and results of tests: a study with people
  # or animals; no sign and no results: a text about people
  # (an age or a percentage of women alone can be about anyone, as in the
  # introduction: it must be in the method, or in a text that names
  # participants)
  thin <- people == 1 & ((d$sample_own > 0 & d$sample_meth == 0 & d$unit < 8) |
    (d$animal_own == 1 & d$animal_meth == 0 & d$vert_ta == 0 & d$vert_src < 2 & d$vert < 5))
  out[out == "own" & thin & own_n <= 2 & own_mod == 0] <- "uncertain"
  out[out == "uncertain" & ((people >= 1 & results & !thin) | d$animal_own >= 2 | d$animal_meth > 0)] <- "own"
  out[out == "uncertain" & d$vert_ta > 0 & results &
        (d$vert_src >= 5 | (d$vert >= 10 & (d$generic_own > 0 | d$animal_own > 0)) | d$vert >= 20)] <- "own"
  people <- people - thin
  silent <- out == "uncertain" & people == 0 & !results & d$individual == 0 & d$unit_src <= 2 & d$n_sent >= 30
  out[silent] <- "none"
  # a case report is about a patient of the authors
  # (some journals publish these as letters)
  out[d$case_ta > 0 & (!comment | (d$declared_comment > 0 & d$unit >= 5))] <- "own"
  # the signs are English words
  out[d$other_language > 0] <- "other_language"
  out[d$n_chars == 0] <- "no_text"
  data.frame(out = out, review = review, comment = comment, open = open, future_n = future_n,
             own_mod = own_mod, few = few, silent = silent)
}

#' Where a paper's data came from
#'
#' Sorts each paper by where its data came from, to decide whether an ethics
#' statement is expected (#695, point 18). See the comments at the top of
#' `R/data-source.R` for the signs and how the rule was made and tested.
#'
#' @param paper a paper object, a paper list, or a table of sentences with
#'   `paper_id`, `text`, `header` and `section_type` columns
#' @param info a table with `paper_id` and `title`, for a table of sentences
#'   (read from the papers otherwise)
#' @param prev the results of other modules that ran before, as a named list
#'   of module outputs (`power`, `stat_p_exact`, `stat_check`, `repo_check`,
#'   `data_check`, `prereg_check`); the text alone is used for any that is
#'   missing, and p-values are then found in the text
#'
#' @returns a list with `summary` (one row per paper: `paper_id`,
#'   `data_source`, `needs_ethics`, `signs`) and `evidence` (the sentences
#'   behind it, with a `sign` column). `data_source` is one of "own" (the
#'   authors collected the data, now or earlier, or will: a protocol),
#'   "existing_records" (existing records obtained for this study),
#'   "existing_unclear" (existing data, neither open nor obtained wording),
#'   "open_resource", "none" (no data about people), "uncertain",
#'   "other_language" (an article that is not in English) or "no_text".
#'   `needs_ethics` is TRUE for the first three, FALSE for
#'   "open_resource" and "none", and NA otherwise.
#' @keywords internal
.data_source <- function(paper, info = NULL, prev = list()) {
  sent <- text_search(paper)
  if (is.data.frame(paper)) {
    ids <- unique(as.character(paper$paper_id))
  } else {
    ids <- paper_id(paper)
  }
  ids <- ids[!is.na(ids)]
  sent$paper_id <- as.character(sent$paper_id)
  sent <- sent[sent$paper_id %in% ids, , drop = FALSE]
  if (is.null(info) && !is.data.frame(paper)) {
    info <- tryCatch(paper_table(paper, "info"), error = function(e) NULL)
  }
  title <- stats::setNames(rep("", length(ids)), ids)
  if (is.data.frame(info) && "title" %in% names(info) && nrow(info)) {
    t <- as.character(info$title)
    t[is.na(t)] <- ""
    title[as.character(info$paper_id)[as.character(info$paper_id) %in% ids]] <- t[as.character(info$paper_id) %in% ids]
  }
  type <- rep("", length(ids))
  if (is.data.frame(info) && "article_type" %in% names(info)) {
    type <- as.character(info$article_type)[match(ids, as.character(info$paper_id))]
  }
  pid <- sent$paper_id
  txt <- as.character(sent$text)
  txt[is.na(txt)] <- ""
  header <- as.character(sent$header)
  header[is.na(header)] <- ""
  is_abstract <- sent$section_type %in% "abstract" | tolower(trimws(header)) == "abstract"
  cnt <- \(flag) .ds_count(flag, pid, ids)

  # each paper's sentences, found once: comparing every sentence with every
  # paper took 47 seconds for 4,000 papers
  by_paper <- split(seq_along(pid), factor(pid, levels = ids))
  abstract <- vapply(by_paper, \(r) paste(txt[r[is_abstract[r]]], collapse = " "), character(1))
  # recycle0: an empty paper list has no ids, and paste() would still give
  # one " . ", so the table of signs could not be made
  ta <- paste(title, ".", abstract, recycle0 = TRUE)

  # each sentence: whose study, and when
  first <- .ds_has(.ds_first, txt)
  others <- .ds_has(.ds_others, txt, ignore.case = FALSE)
  ours <- .ds_has(.ds_ours, txt)
  named <- .ds_has(.ds_named, txt, ignore.case = FALSE)
  future <- .ds_has(.ds_future, txt)
  no_recruit <- .ds_has(.ds_no_recruit, txt)
  cohort <- .ds_has(.ds_cohort, txt)
  simulated <- .ds_has("\\bsimulat", txt)
  meth_head <- .ds_has(.ds_head_method, header)
  # a part about the data or the method; open-resource wording also counts
  # in the abstract
  # (not in the statement on the availability of the authors' own data)
  credit <- .ds_has(.ds_head_credit, header) |
    sent$section_type %in% c("acknowledgment", "author_contributions", "funding", "coi", "data_availability")
  src_head <- .ds_has(.ds_head_source, header) & !credit
  src_abs <- src_head | is_abstract

  # a sign counts in a sentence about people or animals, outside the parts
  # that thank people or say who did what
  human <- .ds_has(.ds_human, txt)
  vertebrate <- .ds_has(.ds_vertebrate, txt)
  unit <- .ds_has(.ds_unit, txt)
  # (in a paper about insects, plants or cells, only the words that nobody
  # uses for those)
  species <- vertebrate & .ds_has(.ds_species, txt) & !.ds_has(.ds_reagent, txt)
  other_life <- cnt(.ds_has(.ds_other_life, txt))
  other_paper <- other_life >= 10 & (other_life > 3 * cnt((unit | species) & !others) |
    (.ds_has(.ds_other_life, ta) & !.ds_has(.ds_species, ta) & !.ds_has(.ds_human, ta)))
  loose <- unname(other_paper[pid])
  human[loose] <- unit[loose]
  vertebrate[loose] <- species[loose]
  under_people <- .ds_has(r"---(participant|subjects|patients|respondents|recruit)---", header)
  not_consent <- .ds_has(.ds_not_consent, txt)
  f_unit <- cnt(unit & !others & !credit)
  f_unit_src <- cnt(unit & !others & src_head)
  f_human <- cnt(human & !others & !credit)
  f_human_src <- cnt(human & !others & src_head)
  f_vert <- cnt(species & !others & !credit)
  vert_paper <- f_vert >= 8 & .ds_has(.ds_species, ta)
  f_vert_src <- cnt(vertebrate & !others & (src_head | meth_head))

  own_rows <- logical(length(txt))
  f <- list()
  for (k in names(.ds_kinds)) {
    hit <- .ds_has(.ds_kinds[[k]], txt)
    if (k == "animal") hit <- hit | (vertebrate & .ds_has(paste0(.ds_vertebrate, .ds_animal_verbs), txt))
    hit <- hit & !no_recruit & !credit & !simulated
    hit <- hit & switch(k,
      consent = !not_consent,
      # (not the people who coded the data)
      recruit = (human | under_people) & !.ds_has(.ds_helpers, txt),
      pay = human | under_people | .ds_has(r"---((?-i:Prolific|MTurk|Mechanical\s+Turk|CloudResearch))---", txt),
      sample = human | vertebrate | under_people,
      procedure = human | vertebrate | under_people,
      interview = human | under_people | .ds_has("interviews?|interviewed|focus\\s+groups?", txt),
      # (a paper about one species often gives only its Latin name)
      animal = (vertebrate | (unname(vert_paper[pid]) & !.ds_has(.ds_other_life, txt))) & !.ds_has(.ds_not_specimen, txt),
      # "surveys were conducted at 40 plots", "tissue was taken from the leaf"
      survey = human | under_people | .ds_has("questionnaire|respondent|online\\s+survey", txt),
      specimen = !.ds_has(.ds_not_specimen, txt) & (human | vertebrate | .ds_has("\\b(teeth|molars|premolars|donors?|blood|serum|saliva)\\b", txt)),
      TRUE)
    oth <- hit & ((others & !(k %in% c("recruit", "pay") & ours)) | (k == "recruit" & cohort & !first) | (named & !first))
    fut <- hit & !oth & future
    own <- hit & !oth & !fut
    f[[paste0(k, "_own")]] <- cnt(own)
    f[[paste0(k, "_meth")]] <- cnt(own & meth_head)
    f[[paste0(k, "_first")]] <- cnt(own & first)
    f[[paste0(k, "_fut")]] <- cnt(fut)
    if (k %in% .ds_people_kinds) own_rows <- own_rows | own
  }
  # (not a deposit the authors made: "deposited in the Gene Expression Omnibus")
  open_hit <- .ds_has(paste(.ds_open_resources, collapse = "|"), txt, ignore.case = FALSE) &
    !credit & !.ds_has(r"---(\b(deposited|accession)\b)---", txt)
  public_hit <- .ds_has(.ds_public, gsub(.ds_public_tool, " ", txt, ignore.case = TRUE, perl = TRUE)) &
    !.ds_has(.ds_not_public, txt)
  records_hit <- .ds_has(.ds_records, txt)
  existing_hit <- .ds_has(.ds_existing, txt) & !others
  earlier_hit <- .ds_has(.ds_earlier, txt)
  aggregate_hit <- .ds_has(.ds_aggregate, txt)
  # (not "No datasets were generated or analysed during the current study",
  # which authors choose from a list when they share nothing)
  no_data_hit <- .ds_has(.ds_no_data, txt) & !credit
  individual_hit <- .ds_has(.ds_individual, txt) & !others
  f$future <- cnt(future)
  f$aggregate <- cnt(aggregate_hit)
  f$individual <- cnt(individual_hit)
  f$museum <- cnt(.ds_has(.ds_museum, txt) & !others)
  f$public_src <- cnt(public_hit & src_abs)
  f$open_src <- cnt(open_hit & src_abs)
  f$open_any <- cnt(open_hit)
  f$open_title <- as.integer(.ds_has(paste(.ds_open_resources, collapse = "|"), title, ignore.case = FALSE))
  f$records <- cnt(records_hit)
  f$no_recruit <- cnt(no_recruit)
  f$no_data <- cnt(no_data_hit)
  f$earlier <- cnt(earlier_hit)
  f$existing <- cnt(existing_hit)
  f$existing_src <- cnt(existing_hit & src_head)
  f$named_src <- cnt(named & !others & src_head)
  for (k in names(.ds_body)) f[[paste0(k, "_body")]] <- cnt(.ds_has(.ds_body[[k]], txt))
  f$n_chars <- cnt(nchar(txt))
  f$unit <- f_unit
  f$unit_src <- f_unit_src
  f$vert <- f_vert
  f$vert_src <- f_vert_src
  f$human <- f_human
  f$human_src <- f_human_src
  f$n_sent <- cnt(rep(TRUE, length(txt)))
  # an article in another language: fewer than half of its sentences hold one
  # of the most common English words (95% or more do in an English article)
  sentence <- nchar(txt) >= 40
  n_sentence <- cnt(sentence)
  f$other_language <- as.integer(n_sentence >= 10 &
    cnt(sentence & .ds_has(r"---(\b(the|of|and|was|were|is|are|with)\b)---", txt)) < n_sentence / 2)
  f$other_life <- other_life

  # title and abstract, and the headings
  for (k in names(.ds_type)) f[[paste0(k, "_ta")]] <- as.integer(.ds_has(.ds_type[[k]], ta))
  f$comment_title <- as.integer(.ds_has(.ds_comment_title, title))
  f$review_title <- as.integer(.ds_has(.ds_review_title, title) | .ds_has(.ds_type$review, title))
  declared_comment <- .ds_has(.ds_declared$comment, type)
  f$declared_comment <- as.integer(declared_comment & f$comment_title == 0)
  f$comment_title <- as.integer(f$comment_title > 0 | declared_comment)
  f$review_ta <- as.integer(f$review_ta > 0 | .ds_has(.ds_review_title, title) | (.ds_has(.ds_declared$review, type) & !declared_comment))
  f$vert_ta <- as.integer(.ds_has(.ds_species, ta))
  f$case_ta <- as.integer(.ds_has(.ds_case, ta))
  f$existing_ta <- as.integer(.ds_has(.ds_existing, ta))
  f$named_ta <- as.integer(.ds_has(.ds_named, ta, ignore.case = FALSE))
  heads <- lapply(unname(by_paper), \(r) { h <- unique(header[r]); h[nzchar(h)] })
  f$head_participants <- vapply(heads, \(h) sum(.ds_has(.ds_head_participants, h)), integer(1))
  f$head_method <- vapply(heads, \(h) sum(.ds_has(.ds_head_method, h)), integer(1))
  f$named_head <- vapply(heads, \(h) sum(.ds_has(.ds_named, h, ignore.case = FALSE)), integer(1))
  m <- .ds_module_signs(prev, ids, if (is.data.frame(paper)) NULL else paper)
  d <- as.data.frame(c(f, m))
  d$paper_id <- ids

  # the rule ----
  rule <- .ds_rule(d)
  out <- rule$out

  needs <- ifelse(out %in% c("own", "existing_records", "existing_unclear"), TRUE,
           ifelse(out %in% c("open_resource", "none"), FALSE, NA))

  # what the decision rested on, in words: only the signs behind the class
  # the paper got, so that outweighed signs are not listed as reasons ----
  sign_words <- c(consent = "consent", recruit = "recruitment", pay = "payment or a recruitment platform",
                  sample = "a sample description", procedure = "what participants did",
                  interview = "interviews or focus groups", animal = "animals kept, caught or handled",
                  survey = "a questionnaire or survey", specimen = "samples taken from people or animals")
  signs <- vapply(seq_along(ids), \(i) {
    people_s <- c(sign_words[unlist(d[i, paste0(.ds_people_kinds, "_own")]) > 0],
                  if (d$head_participants[i] > 0) "a Participants or Procedure heading")
    existing_s <- c(if (d$existing_ta[i] + d$existing_src[i] + d$existing[i] > 0) "existing-data wording",
                    if (d$earlier[i] > 0 || d$dep_earlier_text[i] > 0) "an earlier study",
                    if (d$named_ta[i] + d$named_src[i] + d$named_head[i] > 0) "a named study, survey or cohort",
                    if (d$no_recruit[i] > 0) "a statement that nobody was recruited")
    type_s <- c(if (rule$review[i]) "a review or meta-analysis named in the title or abstract",
                if (d$tutorial_ta[i] > 0) "a tutorial or software paper named in the title or abstract",
                if (d$simulation_ta[i] > 0) "a simulation study named in the title or abstract",
                if (rule$comment[i]) "a commentary",
                if (d$review_body[i] >= 2) "a literature search",
                if (d$simulation_body[i] >= 3) "simulations",
                if (d$theory_body[i] > 0) "theorems or proofs",
                if (d$papers_body[i] > 0) "coding of published papers",
                if (d$aggregate[i] >= 2 && d$individual[i] == 0) "figures about groups or things",
                if (d$no_data[i] > 0) "a statement that there are no data",
                if (d$sim_cols[i] + d$sim_files[i] > 0 && rule$own_mod[i] == 0) "simulation files in the authors' deposit",
                if (rule$few[i]) "a text that hardly names participants or patients",
                if (rule$silent[i]) "no sign that the authors collected data and no statistical results")
    s <- switch(out[i],
      own = c(people_s, if (rule$future_n[i] > 0) "collection in the future tense",
              if (rule$own_mod[i] > 0) "results of other modules (preregistration, power analysis, tests or shared data)"),
      existing_records = c(existing_s, "signs of records obtained for this study"),
      existing_unclear = c(existing_s, people_s),
      open_resource = c(if (rule$open[i]) "a well-known open resource",
                        if (d$public_src[i] > 0) "wording that the data are openly available"),
      none = type_s,
      uncertain = c(people_s, existing_s, type_s),
      character(0))
    paste(s, collapse = "; ")
  }, character(1))
  summary <- data.frame(paper_id = ids, data_source = out, needs_ethics = needs, signs = signs)

  # the sentences behind each decision ----
  cls <- stats::setNames(out, ids)[pid]
  sign <- rep(NA_character_, length(txt))
  sign[cls %in% "own" & (own_rows | future)] <- "own"
  sign[cls %in% c("existing_records", "existing_unclear") & (existing_hit | earlier_hit | no_recruit | (named & !others & src_head))] <- "existing"
  sign[cls %in% "existing_records" & records_hit] <- "records"
  sign[cls %in% "open_resource" & (open_hit | (public_hit & src_abs))] <- "open"
  sign[cls %in% "none" & (no_data_hit | aggregate_hit | (is_abstract & .ds_has(paste(unlist(.ds_type[names(.ds_type) != "protocol"]), collapse = "|"), txt)))] <- "none"
  evidence <- sent[!is.na(sign), , drop = FALSE]
  evidence$sign <- sign[!is.na(sign)]

  list(summary = summary, evidence = evidence, features = d)
}
