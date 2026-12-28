(ns codenames.words
  (:require [clojure.string :as str]))

(defn word-key
  "Normalises a card or clue to the form used by the embeddings, e.g. \"St. Patrick\" -> \"st_patrick\"."
  [s]
  (-> (str/lower-case s)
      (str/replace #"['’]" "")
      (str/replace #"[^a-z0-9éíñöüç]+" "_")
      (str/replace #"^_+|_+$" "")))

(def ^:private ignored-parts
  #{"the" "and" "for" "with" "from" "you" "are" "all" "your" "who" "out"})

(defn parts [k]
  (str/split k #"_"))

(def ^:private suffixes
  [["ies" "y"] ["ied" "y"] ["ves" "f"] ["sses" "ss"] ["ings" ""] ["ing" ""] ["ers" ""] ["er" ""]
   ["ed" ""] ["es" ""] ["ly" ""] ["s" ""] ["e" ""] ["y" ""]])

(defn- strip-suffix [w]
  (or (some (fn [[suffix replacement]]
              (when (and (str/ends-with? w suffix)
                         (>= (- (+ (count w) (count replacement)) (count suffix)) 3))
                (-> (subs w 0 (- (count w) (count suffix)))
                    (str replacement))))
            suffixes)
      w))

(def ^:private irregular
  {"teeth" "tooth", "feet" "foot", "geese" "goose", "mice" "mouse", "lice" "louse", "dice" "die"
   "men" "man", "women" "woman", "children" "child", "people" "person", "oxen" "ox"
   "flew" "fly", "flown" "fly", "fell" "fall", "fallen" "fall", "drove" "drive", "driven" "drive"
   "rang" "ring", "rung" "ring", "sang" "sing", "sung" "sing", "song" "sing", "sank" "sink"
   "struck" "strike", "stuck" "stick", "threw" "throw", "thrown" "throw", "froze" "freeze"
   "frozen" "freeze", "caught" "catch", "bought" "buy", "taught" "teach", "wore" "wear"
   "worn" "wear", "wrote" "write", "written" "write", "drew" "draw", "drawn" "draw"
   "blew" "blow", "blown" "blow", "stole" "steal", "stolen" "steal", "slept" "sleep", "kept" "keep"
   "swam" "swim", "swum" "swim", "swung" "swing", "led" "lead", "shot" "shoot"})

(defn- undouble [w]
  (let [n (count w)]
    (if (and (> n 3) (= (nth w (dec n)) (nth w (- n 2))))
      (subs w 0 (dec n))
      w)))

(defn stem
  "A deliberately aggressive stem, used only to decide whether two words are forms of each other."
  [w]
  (-> (irregular w w)
      (str/replace #"our(s|ed|ing)?$" "or$1")
      (str/replace #"([bt])re(s?)$" "$1er$2")
      strip-suffix
      strip-suffix
      undouble))

(def ^:private families
  "Words of the same family that spelling rules alone would miss."
  [#"adventur.*" #"alchem.*" #"all(y|ies|ied|iances?)" #"alp(s|ine)" #"ang(er.*|ry|rily)" #"architect.*" #"argentin.*" #"athlet.*" #"authentic.*"
   #"bak(e.*|ing)" #"beaut.*" #"belie[fv].*" #"biolog.*" #"bit(es?|ing|ten)" #"break(s|ers?|ing)?|broken?" #"brid(es?|al)" #"brit(ain|ish|ons?|annia)" #"brut(e|al).*" #"bur(y|ied|ials?|ying)"
   #"canad.*" #"cancel.*" #"capt(ive|ivity|ur).*" #"cent(er|re|ral).*" #"che(ck|que)s?" #"china(town)?|chinese" #"circ(le|ul).*" #"cit(es?|ed|ing|ations?)" #"clos(e.*|ing|ures?)" #"colon(y|ies|ial.*|ists?)" #"coloss.*" #"combin.*|combos?" #"com(ics?|edy|edies|edians?|ical)" #"conduct.*" #"conque.*" #"convers.*" #"cow(s|boys?|girls?|hands?)?" #"crim(e|inal).*" #"criti.*" #"cub(es?|ic|ed)" #"curl.*"
   #"danish|danes?|denmark" #"dark.*" #"dea(d|th).*|die[ds]?|dying" #"deep.*|depths?" #"defen[cds].*" #"deliver.*" #"dent(al|ist).*" #"destr(oy|uct).*" #"detect.*" #"develop.*" #"diplom.*" #"direct.*" #"dis[ck](s|ettes?)?" #"doc(s|tors?)?" #"dr(iv.*|ove)" #"dutch|holland"
   #"eas(e|y|ily|ier|iest)" #"eat.*|ate" #"educat.*" #"electr.*" #"embarrass.*" #"emp(ire|eror|ress).*" #"energ.*" #"engineer.*" #"engl.*" #"ent(er|ers|ered|ering|ry|ries|rances?)" #"entertain.*" #"europ.*|euros?" #"evol[uv].*" #"expan[ds].*" #"explo[ds].*"
   #"fac(es?|ed|ials?|ing)" #"factor(y|ies|io)" #"fame.*|famous.*" #"fast.*" #"fertil.*" #"figur.*" #"fl(y|ies|ew|own|ying|yers?|ights?)" #"flor(a|al|ists?)|flower.*" #"foc(us|al).*" #"forg[eo]t.*" #"forg[ia]v.*" #"fossil.*" #"france|french.*" #"frequen.*" #"friend.*" #"fro(st.*|zen?)|freez.*" #"fur(y|ies|ious.*)"
   #"galax.*|galactic" #"gen(es?|etic.*|omes?)" #"generat.*" #"geograph.*" #"glaci.*" #"govern.*|govt" #"grac(es?|ed|eful|ious.*)" #"gradua.*" #"gravit.*" #"gree(ce|ks?)|grec.*"
   #"hibernat.*" #"hid(es?|den|ing|eouts?)" #"high.*|heights?" #"hol(y|ier|iness)" #"honest.*" #"hono(u?r).*" #"horse.*" #"hot|hotter|hottest|heat.*" #"hostil.*" #"hung(er|r).*" #"hungar.*"
   #"imagin.*" #"incredibl.*" #"independen.*" #"industr.*" #"inspect.*" #"instruct.*" #"insur.*" #"intell(ig|ect).*" #"invisib.*" #"ireland|irish.*" #"isl(and|e).*" #"ital(y|ia|ians?|iano)"
   #"jewel.*" #"japan.*" #"laugh.*" #"law.*" #"learn.*" #"liber(ty|ties|at.*)" #"librar.*" #"litera.*" #"lone(ly|liness|some|rs?)?" #"long(er|est)?|lengths?" #"los(t|e|es|ers?|ing|s|ses)" #"luck.*"
   #"machin.*" #"mad(ness|man|men|ly)?" #"magic.*" #"magnet.*" #"malt(a|ese)" #"manag.*" #"mandat.*" #"marr(y|ie[ds]|iages?|ying)" #"mars|martians?" #"medic.*|meds" #"memor.*|memoirs?" #"merc(y|iful.*|iless.*)" #"mexic.*" #"microscop.*" #"migrat.*" #"mirac(le|ul).*" #"mon(ey|etary)" #"monks?|monast.*" #"monst.*" #"mov(e|e[ds]|ers?|ing|ements?)" #"music.*" #"muta.*" #"myster.*"
   #"nation.*" #"nav(y|al|ies)" #"nerv.*" #"nob(le|ility).*" #"norm(s|al.*)?" #"north.*" #"norw.*" #"nucle.*" #"odyss.*" #"olymp.*" #"operat.*" #"ordinar.*"
   #"pay.*|paid" #"philosoph.*" #"photo.*" #"pian.*" #"pira[ct].*" #"play.*" #"poe[mt].*" #"poland|polish" #"pol(es?|ar.*)" #"politi.*" #"portug.*" #"presum.*" #"priva(te|cy).*" #"prohibit.*" #"pro(ve[dnrs]?|ving|ofs?)" #"pursu.*"
   #"read(s|y|ers?|ing|iness)?" #"real.*" #"rebel.*" #"redeem.*|redempt.*" #"rent.*" #"resid.*" #"revis.*" #"revol(t|ut).*" #"rhythm.*" #"rid(es?|ers?|ing|den)" #"rob(s|bed|bers?|bery|beries|bing)?" #"robo.*" #"rom(e|a|ans?|ano)" #"rot(s|ten|ting)?" #"rotat.*" #"russ.*"
   #"safe.*" #"sail.*" #"sal(t.*|ine)" #"sav(e.*|ing.*|iou?rs?)" #"scho(ol|lar).*" #"scien.*" #"scot(s|ch|land|tish|ia|sman)" #"secre(t|cy).*" #"secur.*" #"sell.*|sold|sales?" #"seri(es|al.*)" #"serv.*" #"shad(e|ow|y).*" #"shak(es?|ers?|en|ing|y)|shook" #"shel(f|fie|ves|ving)" #"shoot.*|shots?|shotguns?" #"silen.*" #"simpl.*" #"simulat.*|sims?" #"sing(s|in|ers?|ing)?|s[aou]ng(s|writers?|lines)?" #"skat.*" #"slee?p.*" #"slid(e.*|ing)" #"snow.*" #"soci(al|et).*" #"south.*" #"spac(e.*|ious)|spatial" #"spain|spani.*" #"speak.*|spoken?|speech.*" #"sp(y|ie[ds]|ying)" #"spin(es?|al)" #"stab(le|il).*" #"stor(e[ds]?|ing|age)" #"str(ong|ength).*" #"styl.*" #"subscri.*" #"sun(?!day).*" #"suppl(y|ie).*" #"surg(eon|er|ical).*" #"susp(ect|ici).*" #"swed.*" #"sw(eep|ept).*" #"switch.*" #"switzerland|swiss"
   #"teen.*" #"telegra.*" #"theat.*" #"theor.*" #"thie[fv].*|theft.*" #"think.*|thought.*" #"tim(e.*|ing)" #"titan.*" #"tour(s|ed|ing|is.*)?" #"travel.*" #"trick.*" #"tru(e.*|th.*|ly|st.*)" #"turk.*"
   #"uni(on.*|te.*|ty|fi.*)" #"vaccin.*" #"vent(s|ilat.*)?" #"venice|veneti.*" #"vienn.*" #"vir(us.*|al)" #"vis(ion|ual).*" #"volcan.*" #"wait.*" #"wales|welsh.*" #"wid(e.*|th.*)" #"witch.*" #"wood.*" #"work.*" #"wr(it.*|ote)" #"young.*|youth.*"
   #"achiev.*" #"boat.*" #"und(ies|erwear|erpants)" #"batter(y|ies)" #"bod(y|ies|ily)" #"built|build.*" #"camp.*" #"command.*" #"conten[dt].*|contest.*" #"count(s|ed|ing|downs?)?"
   #"cross.*" #"eye.*" #"fantas.*" #"farm.*" #"fish.*" #"forr?est.*" #"freshm[ae]n" #"gran(s|ny|nies|dmas?|dmothers?)?"
   #"hair.*" #"judg.*|judic.*" #"key(s|boards?|pads?)?" #"knock.*" #"modul.*" #"ros(es?|a|y|ie)" #"snap.*" #"solita.*"
   #"spr(ing|ings|ung|ang)" #"surf.*" #"thick.*" #"trojans?|troy" #"unnecessar.*" #"war(s|fare|time|riors?)?"])

(def ^:private family
  "The family a word belongs to, if any."
  (memoize (fn [w] (first (keep-indexed (fn [i pattern] (when (re-matches pattern w) i)) families)))))

(defn- singular [w shortest]
  (if (and (>= (count w) shortest) (str/ends-with? w "s") (not (str/ends-with? w "ss")))
    (subs w 0 (dec (count w)))
    w))

(defn- related-form? [clue part]
  (or (str/includes? clue (singular part 5))
      (str/includes? part (singular clue 4))
      (= (stem clue) (stem part))
      (some-> (family clue) (= (family part)))))

(defn variants?
  "Whether two clues are too alike to be worth suggesting together."
  [a b]
  (or (= (stem a) (stem b))
      (and (or (> (min (count a) (count b)) 3)
               (<= (abs (- (count a) (count b))) 1))
           (or (str/starts-with? a b)
               (str/starts-with? b a)))))

(defn blocking-parts
  "The parts of the visible card keys that a clue may not be a form of."
  [card-keys]
  (into #{}
        (comp (mapcat parts)
              (filter #(> (count %) 2))
              (remove ignored-parts))
        card-keys))

(defn clue-allowed? [blocking clue]
  (and (some? (re-matches #"[a-zéíñöüç]+" clue))
       (not-any? #(related-form? clue %) blocking)))
