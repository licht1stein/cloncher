(ns matching (:require [clojure.string :as s]))

;; Python's str.isspace also includes the four ASCII information separators.
(def spaces
  (set (mapv char (concat (range 9 14) (range 28 33) [133 160 5760]
                         (range 8192 8203) [8232 8233 8239 8287 12288]))))
(def word-pattern (re-pattern (str "[^_:/›()\\[\\]," (s/join "" spaces) "]+")))

;; Unicode 16.0.0 default full case folding, generated from Python str.casefold
;; for changed non-ASCII code points. Parallel strings encode 1:1 mappings.
(def folds
  (merge
    (zipmap
      (seq (str
          "µÀÁÂÃÄÅÆÇÈÉÊËÌÍÎÏÐÑÒÓÔÕÖØÙÚÛÜÝÞĀĂĄĆĈĊČĎĐĒĔĖĘĚĜĞĠĢĤĦĨĪĬĮĲĴĶĹĻĽĿŁŃŅŇŊŌŎŐŒŔŖŘŚŜŞŠŢŤ"
          "ŦŨŪŬŮŰŲŴŶŸŹŻŽſƁƂƄƆƇƉƊƋƎƏƐƑƓƔƖƗƘƜƝƟƠƢƤƦƧƩƬƮƯƱƲƳƵƷƸƼǄǅǇǈǊǋǍǏǑǓǕǗǙǛǞǠǢǤǦǨǪǬǮǱǲǴǶǷǸǺ"
          "ǼǾȀȂȄȆȈȊȌȎȐȒȔȖȘȚȜȞȠȢȤȦȨȪȬȮȰȲȺȻȽȾɁɃɄɅɆɈɊɌɎͅͰͲͶͿΆΈΉΊΌΎΏΑΒΓΔΕΖΗΘΙΚΛΜΝΞΟΠΡΣΤΥΦΧΨΩΪΫς"
          "ϏϐϑϕϖϘϚϜϞϠϢϤϦϨϪϬϮϰϱϴϵϷϹϺϽϾϿЀЁЂЃЄЅІЇЈЉЊЋЌЍЎЏАБВГДЕЖЗИЙКЛМНОПРСТУФХЦЧШЩЪЫЬЭЮЯѠѢѤѦѨ"
          "ѪѬѮѰѲѴѶѸѺѼѾҀҊҌҎҐҒҔҖҘҚҜҞҠҢҤҦҨҪҬҮҰҲҴҶҸҺҼҾӀӁӃӅӇӉӋӍӐӒӔӖӘӚӜӞӠӢӤӦӨӪӬӮӰӲӴӶӸӺӼӾԀԂԄԆԈԊԌԎԐ"
          "ԒԔԖԘԚԜԞԠԢԤԦԨԪԬԮԱԲԳԴԵԶԷԸԹԺԻԼԽԾԿՀՁՂՃՄՅՆՇՈՉՊՋՌՍՎՏՐՑՒՓՔՕՖႠႡႢႣႤႥႦႧႨႩႪႫႬႭႮႯႰႱႲႳႴႵႶႷႸႹႺ"
          "ႻႼႽႾႿჀჁჂჃჄჅჇჍᏸᏹᏺᏻᏼᏽᲀᲁᲂᲃᲄᲅᲆᲇᲈᲉᲐᲑᲒᲓᲔᲕᲖᲗᲘᲙᲚᲛᲜᲝᲞᲟᲠᲡᲢᲣᲤᲥᲦᲧᲨᲩᲪᲫᲬᲭᲮᲯᲰᲱᲲᲳᲴᲵᲶᲷᲸᲹᲺᲽᲾᲿḀḂḄḆḈ"
          "ḊḌḎḐḒḔḖḘḚḜḞḠḢḤḦḨḪḬḮḰḲḴḶḸḺḼḾṀṂṄṆṈṊṌṎṐṒṔṖṘṚṜṞṠṢṤṦṨṪṬṮṰṲṴṶṸṺṼṾẀẂẄẆẈẊẌẎẐẒẔẛẠẢẤẦẨẪẬẮẰ"
          "ẲẴẶẸẺẼẾỀỂỄỆỈỊỌỎỐỒỔỖỘỚỜỞỠỢỤỦỨỪỬỮỰỲỴỶỸỺỼỾἈἉἊἋἌἍἎἏἘἙἚἛἜἝἨἩἪἫἬἭἮἯἸἹἺἻἼἽἾἿὈὉὊὋὌὍὙὛὝὟὨ"
          "ὩὪὫὬὭὮὯᾸᾹᾺΆιῈΈῊΉῘῙῚΊῨῩῪΎῬῸΌῺΏΩKÅℲⅠⅡⅢⅣⅤⅥⅦⅧⅨⅩⅪⅫⅬⅭⅮⅯↃⒶⒷⒸⒹⒺⒻⒼⒽⒾⒿⓀⓁⓂⓃⓄⓅⓆⓇⓈⓉⓊⓋⓌⓍⓎⓏⰀⰁⰂⰃ"
          "ⰄⰅⰆⰇⰈⰉⰊⰋⰌⰍⰎⰏⰐⰑⰒⰓⰔⰕⰖⰗⰘⰙⰚⰛⰜⰝⰞⰟⰠⰡⰢⰣⰤⰥⰦⰧⰨⰩⰪⰫⰬⰭⰮⰯⱠⱢⱣⱤⱧⱩⱫⱭⱮⱯⱰⱲⱵⱾⱿⲀⲂⲄⲆⲈⲊⲌⲎⲐⲒⲔⲖⲘⲚⲜⲞⲠⲢⲤⲦⲨ"
          "ⲪⲬⲮⲰⲲⲴⲶⲸⲺⲼⲾⳀⳂⳄⳆⳈⳊⳌⳎⳐⳒⳔⳖⳘⳚⳜⳞⳠⳢⳫⳭⳲꙀꙂꙄꙆꙈꙊꙌꙎꙐꙒꙔꙖꙘꙚꙜꙞꙠꙢꙤꙦꙨꙪꙬꚀꚂꚄꚆꚈꚊꚌꚎꚐꚒꚔꚖꚘꚚꜢꜤꜦꜨꜪꜬꜮꜲꜴꜶꜸ"
          "ꜺꜼꜾꝀꝂꝄꝆꝈꝊꝌꝎꝐꝒꝔꝖꝘꝚꝜꝞꝠꝢꝤꝦꝨꝪꝬꝮꝹꝻꝽꝾꞀꞂꞄꞆꞋꞍꞐꞒꞖꞘꞚꞜꞞꞠꞢꞤꞦꞨꞪꞫꞬꞭꞮꞰꞱꞲꞳꞴꞶꞸꞺꞼꞾꟀꟂꟄꟅꟆꟇꟉꟋꟌꟐꟖꟘꟚꟜꟵꭰ"
          "ꭱꭲꭳꭴꭵꭶꭷꭸꭹꭺꭻꭼꭽꭾꭿꮀꮁꮂꮃꮄꮅꮆꮇꮈꮉꮊꮋꮌꮍꮎꮏꮐꮑꮒꮓꮔꮕꮖꮗꮘꮙꮚꮛꮜꮝꮞꮟꮠꮡꮢꮣꮤꮥꮦꮧꮨꮩꮪꮫꮬꮭꮮꮯꮰꮱꮲꮳꮴꮵꮶꮷꮸꮹꮺꮻꮼꮽꮾꮿＡ"
          "ＢＣＤＥＦＧＨＩＪＫＬＭＮＯＰＱＲＳＴＵＶＷＸＹＺ𐐀𐐁𐐂𐐃𐐄𐐅𐐆𐐇𐐈𐐉𐐊𐐋𐐌𐐍𐐎𐐏𐐐𐐑𐐒𐐓𐐔𐐕𐐖𐐗𐐘𐐙𐐚𐐛𐐜𐐝𐐞𐐟𐐠𐐡𐐢𐐣𐐤𐐥𐐦𐐧𐒰𐒱𐒲𐒳𐒴𐒵𐒶𐒷𐒸𐒹𐒺𐒻𐒼𐒽𐒾"
          "𐒿𐓀𐓁𐓂𐓃𐓄𐓅𐓆𐓇𐓈𐓉𐓊𐓋𐓌𐓍𐓎𐓏𐓐𐓑𐓒𐓓𐕰𐕱𐕲𐕳𐕴𐕵𐕶𐕷𐕸𐕹𐕺𐕼𐕽𐕾𐕿𐖀𐖁𐖂𐖃𐖄𐖅𐖆𐖇𐖈𐖉𐖊𐖌𐖍𐖎𐖏𐖐𐖑𐖒𐖔𐖕𐲀𐲁𐲂𐲃𐲄𐲅𐲆𐲇𐲈𐲉𐲊𐲋𐲌𐲍𐲎𐲏𐲐𐲑𐲒𐲓𐲔𐲕𐲖𐲗"
          "𐲘𐲙𐲚𐲛𐲜𐲝𐲞𐲟𐲠𐲡𐲢𐲣𐲤𐲥𐲦𐲧𐲨𐲩𐲪𐲫𐲬𐲭𐲮𐲯𐲰𐲱𐲲𐵐𐵑𐵒𐵓𐵔𐵕𐵖𐵗𐵘𐵙𐵚𐵛𐵜𐵝𐵞𐵟𐵠𐵡𐵢𐵣𐵤𐵥𑢠𑢡𑢢𑢣𑢤𑢥𑢦𑢧𑢨𑢩𑢪𑢫𑢬𑢭𑢮𑢯𑢰𑢱𑢲𑢳𑢴𑢵𑢶𑢷𑢸𑢹𑢺𑢻𑢼𑢽𑢾"
          "𑢿𖹀𖹁𖹂𖹃𖹄𖹅𖹆𖹇𖹈𖹉𖹊𖹋𖹌𖹍𖹎𖹏𖹐𖹑𖹒𖹓𖹔𖹕𖹖𖹗𖹘𖹙𖹚𖹛𖹜𖹝𖹞𖹟𞤀𞤁𞤂𞤃𞤄𞤅𞤆𞤇𞤈𞤉𞤊𞤋𞤌𞤍𞤎𞤏𞤐𞤑𞤒𞤓𞤔𞤕𞤖𞤗𞤘𞤙𞤚𞤛𞤜𞤝𞤞𞤟𞤠𞤡"))
      (seq (str
          "μàáâãäåæçèéêëìíîïðñòóôõöøùúûüýþāăąćĉċčďđēĕėęěĝğġģĥħĩīĭįĳĵķĺļľŀłńņňŋōŏőœŕŗřśŝşšţť"
          "ŧũūŭůűųŵŷÿźżžsɓƃƅɔƈɖɗƌǝəɛƒɠɣɩɨƙɯɲɵơƣƥʀƨʃƭʈưʊʋƴƶʒƹƽǆǆǉǉǌǌǎǐǒǔǖǘǚǜǟǡǣǥǧǩǫǭǯǳǳǵƕƿǹǻ"
          "ǽǿȁȃȅȇȉȋȍȏȑȓȕȗșțȝȟƞȣȥȧȩȫȭȯȱȳⱥȼƚⱦɂƀʉʌɇɉɋɍɏιͱͳͷϳάέήίόύώαβγδεζηθικλμνξοπρστυφχψωϊϋσ"
          "ϗβθφπϙϛϝϟϡϣϥϧϩϫϭϯκρθεϸϲϻͻͼͽѐёђѓєѕіїјљњћќѝўџабвгдежзийклмнопрстуфхцчшщъыьэюяѡѣѥѧѩ"
          "ѫѭѯѱѳѵѷѹѻѽѿҁҋҍҏґғҕҗҙқҝҟҡңҥҧҩҫҭүұҳҵҷҹһҽҿӏӂӄӆӈӊӌӎӑӓӕӗәӛӝӟӡӣӥӧөӫӭӯӱӳӵӷӹӻӽӿԁԃԅԇԉԋԍԏԑ"
          "ԓԕԗԙԛԝԟԡԣԥԧԩԫԭԯաբգդեզէըթժիլխծկհձղճմյնշոչպջռսվտրցւփքօֆⴀⴁⴂⴃⴄⴅⴆⴇⴈⴉⴊⴋⴌⴍⴎⴏⴐⴑⴒⴓⴔⴕⴖⴗⴘⴙⴚ"
          "ⴛⴜⴝⴞⴟⴠⴡⴢⴣⴤⴥⴧⴭᏰᏱᏲᏳᏴᏵвдосттъѣꙋᲊაბგდევზთიკლმნოპჟრსტუფქღყშჩცძწჭხჯჰჱჲჳჴჵჶჷჸჹჺჽჾჿḁḃḅḇḉ"
          "ḋḍḏḑḓḕḗḙḛḝḟḡḣḥḧḩḫḭḯḱḳḵḷḹḻḽḿṁṃṅṇṉṋṍṏṑṓṕṗṙṛṝṟṡṣṥṧṩṫṭṯṱṳṵṷṹṻṽṿẁẃẅẇẉẋẍẏẑẓẕṡạảấầẩẫậắằ"
          "ẳẵặẹẻẽếềểễệỉịọỏốồổỗộớờởỡợụủứừửữựỳỵỷỹỻỽỿἀἁἂἃἄἅἆἇἐἑἒἓἔἕἠἡἢἣἤἥἦἧἰἱἲἳἴἵἶἷὀὁὂὃὄὅὑὓὕὗὠ"
          "ὡὢὣὤὥὦὧᾰᾱὰάιὲέὴήῐῑὶίῠῡὺύῥὸόὼώωkåⅎⅰⅱⅲⅳⅴⅵⅶⅷⅸⅹⅺⅻⅼⅽⅾⅿↄⓐⓑⓒⓓⓔⓕⓖⓗⓘⓙⓚⓛⓜⓝⓞⓟⓠⓡⓢⓣⓤⓥⓦⓧⓨⓩⰰⰱⰲⰳ"
          "ⰴⰵⰶⰷⰸⰹⰺⰻⰼⰽⰾⰿⱀⱁⱂⱃⱄⱅⱆⱇⱈⱉⱊⱋⱌⱍⱎⱏⱐⱑⱒⱓⱔⱕⱖⱗⱘⱙⱚⱛⱜⱝⱞⱟⱡɫᵽɽⱨⱪⱬɑɱɐɒⱳⱶȿɀⲁⲃⲅⲇⲉⲋⲍⲏⲑⲓⲕⲗⲙⲛⲝⲟⲡⲣⲥⲧⲩ"
          "ⲫⲭⲯⲱⲳⲵⲷⲹⲻⲽⲿⳁⳃⳅⳇⳉⳋⳍⳏⳑⳓⳕⳗⳙⳛⳝⳟⳡⳣⳬⳮⳳꙁꙃꙅꙇꙉꙋꙍꙏꙑꙓꙕꙗꙙꙛꙝꙟꙡꙣꙥꙧꙩꙫꙭꚁꚃꚅꚇꚉꚋꚍꚏꚑꚓꚕꚗꚙꚛꜣꜥꜧꜩꜫꜭꜯꜳꜵꜷꜹ"
          "ꜻꜽꜿꝁꝃꝅꝇꝉꝋꝍꝏꝑꝓꝕꝗꝙꝛꝝꝟꝡꝣꝥꝧꝩꝫꝭꝯꝺꝼᵹꝿꞁꞃꞅꞇꞌɥꞑꞓꞗꞙꞛꞝꞟꞡꞣꞥꞧꞩɦɜɡɬɪʞʇʝꭓꞵꞷꞹꞻꞽꞿꟁꟃꞔʂᶎꟈꟊɤꟍꟑꟗꟙꟛƛꟶᎠ"
          "ᎡᎢᎣᎤᎥᎦᎧᎨᎩᎪᎫᎬᎭᎮᎯᎰᎱᎲᎳᎴᎵᎶᎷᎸᎹᎺᎻᎼᎽᎾᎿᏀᏁᏂᏃᏄᏅᏆᏇᏈᏉᏊᏋᏌᏍᏎᏏᏐᏑᏒᏓᏔᏕᏖᏗᏘᏙᏚᏛᏜᏝᏞᏟᏠᏡᏢᏣᏤᏥᏦᏧᏨᏩᏪᏫᏬᏭᏮᏯａ"
          "ｂｃｄｅｆｇｈｉｊｋｌｍｎｏｐｑｒｓｔｕｖｗｘｙｚ𐐨𐐩𐐪𐐫𐐬𐐭𐐮𐐯𐐰𐐱𐐲𐐳𐐴𐐵𐐶𐐷𐐸𐐹𐐺𐐻𐐼𐐽𐐾𐐿𐑀𐑁𐑂𐑃𐑄𐑅𐑆𐑇𐑈𐑉𐑊𐑋𐑌𐑍𐑎𐑏𐓘𐓙𐓚𐓛𐓜𐓝𐓞𐓟𐓠𐓡𐓢𐓣𐓤𐓥𐓦"
          "𐓧𐓨𐓩𐓪𐓫𐓬𐓭𐓮𐓯𐓰𐓱𐓲𐓳𐓴𐓵𐓶𐓷𐓸𐓹𐓺𐓻𐖗𐖘𐖙𐖚𐖛𐖜𐖝𐖞𐖟𐖠𐖡𐖣𐖤𐖥𐖦𐖧𐖨𐖩𐖪𐖫𐖬𐖭𐖮𐖯𐖰𐖱𐖳𐖴𐖵𐖶𐖷𐖸𐖹𐖻𐖼𐳀𐳁𐳂𐳃𐳄𐳅𐳆𐳇𐳈𐳉𐳊𐳋𐳌𐳍𐳎𐳏𐳐𐳑𐳒𐳓𐳔𐳕𐳖𐳗"
          "𐳘𐳙𐳚𐳛𐳜𐳝𐳞𐳟𐳠𐳡𐳢𐳣𐳤𐳥𐳦𐳧𐳨𐳩𐳪𐳫𐳬𐳭𐳮𐳯𐳰𐳱𐳲𐵰𐵱𐵲𐵳𐵴𐵵𐵶𐵷𐵸𐵹𐵺𐵻𐵼𐵽𐵾𐵿𐶀𐶁𐶂𐶃𐶄𐶅𑣀𑣁𑣂𑣃𑣄𑣅𑣆𑣇𑣈𑣉𑣊𑣋𑣌𑣍𑣎𑣏𑣐𑣑𑣒𑣓𑣔𑣕𑣖𑣗𑣘𑣙𑣚𑣛𑣜𑣝𑣞"
          "𑣟𖹠𖹡𖹢𖹣𖹤𖹥𖹦𖹧𖹨𖹩𖹪𖹫𖹬𖹭𖹮𖹯𖹰𖹱𖹲𖹳𖹴𖹵𖹶𖹷𖹸𖹹𖹺𖹻𖹼𖹽𖹾𖹿𞤢𞤣𞤤𞤥𞤦𞤧𞤨𞤩𞤪𞤫𞤬𞤭𞤮𞤯𞤰𞤱𞤲𞤳𞤴𞤵𞤶𞤷𞤸𞤹𞤺𞤻𞤼𞤽𞤾𞤿𞥀𞥁𞥂𞥃")))
    {"ß" "ss" "İ" "i̇" "ŉ" "ʼn" "ǰ" "ǰ" "ΐ" "ΐ" "ΰ" "ΰ"
     "և" "եւ" "ẖ" "ẖ" "ẗ" "ẗ" "ẘ" "ẘ" "ẙ" "ẙ" "ẚ" "aʾ"
     "ẞ" "ss" "ὐ" "ὐ" "ὒ" "ὒ" "ὔ" "ὔ" "ὖ" "ὖ" "ᾀ" "ἀι"
     "ᾁ" "ἁι" "ᾂ" "ἂι" "ᾃ" "ἃι" "ᾄ" "ἄι" "ᾅ" "ἅι" "ᾆ" "ἆι"
     "ᾇ" "ἇι" "ᾈ" "ἀι" "ᾉ" "ἁι" "ᾊ" "ἂι" "ᾋ" "ἃι" "ᾌ" "ἄι"
     "ᾍ" "ἅι" "ᾎ" "ἆι" "ᾏ" "ἇι" "ᾐ" "ἠι" "ᾑ" "ἡι" "ᾒ" "ἢι"
     "ᾓ" "ἣι" "ᾔ" "ἤι" "ᾕ" "ἥι" "ᾖ" "ἦι" "ᾗ" "ἧι" "ᾘ" "ἠι"
     "ᾙ" "ἡι" "ᾚ" "ἢι" "ᾛ" "ἣι" "ᾜ" "ἤι" "ᾝ" "ἥι" "ᾞ" "ἦι"
     "ᾟ" "ἧι" "ᾠ" "ὠι" "ᾡ" "ὡι" "ᾢ" "ὢι" "ᾣ" "ὣι" "ᾤ" "ὤι"
     "ᾥ" "ὥι" "ᾦ" "ὦι" "ᾧ" "ὧι" "ᾨ" "ὠι" "ᾩ" "ὡι" "ᾪ" "ὢι"
     "ᾫ" "ὣι" "ᾬ" "ὤι" "ᾭ" "ὥι" "ᾮ" "ὦι" "ᾯ" "ὧι" "ᾲ" "ὰι"
     "ᾳ" "αι" "ᾴ" "άι" "ᾶ" "ᾶ" "ᾷ" "ᾶι" "ᾼ" "αι" "ῂ" "ὴι"
     "ῃ" "ηι" "ῄ" "ήι" "ῆ" "ῆ" "ῇ" "ῆι" "ῌ" "ηι" "ῒ" "ῒ"
     "ΐ" "ΐ" "ῖ" "ῖ" "ῗ" "ῗ" "ῢ" "ῢ" "ΰ" "ΰ" "ῤ" "ῤ"
     "ῦ" "ῦ" "ῧ" "ῧ" "ῲ" "ὼι" "ῳ" "ωι" "ῴ" "ώι" "ῶ" "ῶ"
     "ῷ" "ῶι" "ῼ" "ωι" "ﬀ" "ff" "ﬁ" "fi" "ﬂ" "fl" "ﬃ" "ffi"
     "ﬄ" "ffl" "ﬅ" "st" "ﬆ" "st" "ﬓ" "մն" "ﬔ" "մե" "ﬕ" "մի"
     "ﬖ" "վն" "ﬗ" "մխ"}))

(defn- fold [text]
  ;; Only non-ASCII characters can require a second mapping. Never
  ;; materialize a sequence or set of the entire desktop catalog.
  (let [lower (s/lower-case text)]
    (reduce (fn [s c] (if-let [v (get folds c)] (s/replace s c v) s))
            lower (distinct (re-seq #"[^\x00-\x7f]" lower)))))

(defn- split-at-breaks [chars breaks]
  (loop [i 0 start 0 words []]
    (if (and (< i (count chars)) (not (contains? breaks (nth chars i))))
      (recur (inc i) start words)
      (let [words (if (= start i) words (conj words (s/join "" (subvec chars start i))))]
        (if (= i (count chars)) words (recur (inc i) (inc i) words))))))

(defn prepare [text]
  (let [text (fold text)
        chars (vec (seq text))
        words (vec (re-seq word-pattern text))]
    [text words (s/join "" (mapv #(first (seq %)) words)) (set chars)]))

(def boundaries #{"-" "_" "."})

;; count and subs address bytes in strings. Compile each query token once,
;; including its prefix score, and scan only non-prefix candidates as vectors.
(defn- compile-token [token]
  (let [chars (vec (seq token))
        bonus (count (filter #(contains? boundaries %) (butlast chars)))]
    [token chars (+ 61 (* 22 (count chars)) (* 8 bonus))]))

(defn- scan [chars word]
  (loop [i 0 pos 0 prev -1 score 0]
    (cond
      (= i (count chars)) score
      (= pos (count word)) nil
      (not= (nth chars i) (nth word pos)) (recur i (inc pos) prev score)
      :else
      (let [edge (or (zero? pos) (contains? boundaries (nth word (dec pos))))
            gap (- pos prev)
            spacing (cond (neg? prev) 0 (= gap 1) 12 :else (- 0 (min 8 gap)))]
        (recur (inc i) (inc pos) pos (+ score 10 (if edge 8 0) spacing))))))

(defn- match-word [[token chars prefix] word]
  (cond (s/starts-with? word token) prefix
        (and (s/includes? word (first chars)) (s/includes? word (last chars)))
        (scan chars (vec (seq word)))))

(defn fuzzy [token word]
  (match-word (compile-token token) word))

(defn- token-score [[token chars prefix :as compiled] text words initials]
  (let [literal (s/includes? text token)
        size (count chars)]
    (loop [n 0 best (if literal (* 10 size) -10000)]
      (if (and (< n (count words)) (< best (- prefix (min 10 n))))
        (let [v (match-word compiled (nth words n))]
          (recur (inc n) (if v (max best (- v (min 10 n))) best)))
        (let [v (when (and (> size 1) (< best (- prefix 15)))
                  (match-word compiled initials))
              best (if v (max best (- v 15)) best)]
          (when (> best -10000) (+ best (if literal 20 0))))))))

(defn- score-tokens [tokens text words initials]
  (loop [n 0 score 0]
    (if (= n (count tokens))
      score
      (when-let [v (token-score (nth tokens n) text words initials)]
        (recur (inc n) (+ score v))))))

(defn- priority [i exact wifi detail metadata score title query]
  (let [[window live order uses network] (or metadata [false false 0 0 nil])
        net (and network (not= "" network))]
    [(if exact 0 1) (if (and wifi net) 0 1)
     (if window 0 1) (if live 0 1)
     (if (get detail 6) 1 0) (get detail 5 0)
     (if net 0 1) (if (= "connected" network) 0 1)
     ;; Within a group, usage breaks ties but must not bury an exact name
     ;; or a title prefix under incidental matches from descriptions.
     order (cond (empty? query) 2 (= title query) 0 (s/starts-with? title query) 1 :else 2)
     (- 0 score (* 4 uses)) i]))

(defn rank [index query details fixed limit ranking]
  (let [trim #(drop-while (fn [c] (contains? spaces c)) %)
        chars (vec (reverse (trim (reverse (trim (seq (fold query)))))))
        query (s/join "" chars)
        raw (split-at-breaks chars spaces)
        tokens (mapv compile-token raw)
        wifi (some #(= "wifi" (s/replace % "-" "")) raw)
        required (set (seq (s/join "" raw)))
        rows (keep
               (fn [i]
                 (let [[text words initials chars] (nth index i)
                       exact (= query (get fixed i))]
                   (when (or exact (every? #(contains? chars %) required))
                     (when-let [score (if exact 0 (score-tokens tokens text words initials))]
                       (let [detail (get details i)
                             title (if (and detail (seq query)) (fold (nth detail 1)) text)]
                         (priority i exact wifi detail (get ranking i) score title query))))))
               (range (count index)))
        ordered (sort rows)]
    (mapv last (cond (nil? limit) ordered
                     (neg? limit) (take (max 0 (+ (count ordered) limit)) ordered)
                     :else (take limit ordered)))))

;; Incremental search. A greedy subsequence match consumes the
;; earliest possible occurrence, so only its suffix can extend the match.
;; Keep raw fuzzy scores even for prefixes: a later gap loses the prefix bonus.
;; Cursors are [remaining-text raw-score prefix? word-penalty].
(defn gap-cost [distance]
  (if (>= distance 7) -8 (- -1 distance)))

(defn- advance [[tail prior prefix? penalty] ch edge?]
  (when-let [at (s/index-of tail ch)]
    (let [adjacent (zero? at)
          before (when-not adjacent (subs tail 0 at))
          boundary (if adjacent edge?
                     (or (s/ends-with? before "-") (s/ends-with? before ".")
                         (s/ends-with? before "_")))
          gap (cond (zero? prior) 0 adjacent 12 (> at 28) -8
                    :else (gap-cost (count (seq before))))]
      [(subs tail (+ at (count ch))) (+ prior 10 gap (if boundary 8 0))
       (and prefix? adjacent) penalty])))

(defn prefix-score [word]
  (if (<= word 0) 83 (if (>= word 10) 73 (- 83 word))))

;; For a single character the literal score is 10. A word prefix always
;; wins (73..83); only the first eight words can improve 10 via a boundary
;; bonus (18 - position). Initials cannot contribute until the second key.
(defn- first-score [line ch]
  (if (s/starts-with? line ch) 83
    (if-let [at (s/index-of line (str " " ch))]
      (prefix-score (count (filterv seq (s/split (subs line 0 at) " "))))
      (if (or (s/includes? line (str "-" ch)) (s/includes? line (str "." ch)))
        (let [words (filterv seq (s/split line " "))]
          (loop [n 0]
            (if (>= n (min 8 (count words))) 10
              (let [word (nth words n) at (s/index-of word ch)
                    before (when at (subs word 0 at))]
                (if (and before (or (s/ends-with? before "-") (s/ends-with? before ".")))
                  (- 18 n) (recur (inc n)))))))
        10))))

(defn- initial? [line ch]
  (or (s/starts-with? line ch) (s/includes? line (str " " ch))))

(defn- begin [line chars]
  ;; We know at least two characters. Reject impossible words before
  ;; allocating cursors, and don't build initials unless both can occur.
  (let [a (first chars) b (second chars) edge? (contains? boundaries a)
        words (filterv seq (s/split line " "))
        pair (fn [word penalty]
               (when-let [hit (advance [word 0 true penalty] a true)]
                 (advance hit b edge?)))
        hits (vec (keep (fn [n]
                          (let [word (nth words n)]
                            (when (and (s/includes? word a) (s/includes? word b))
                              (pair word (min 10 n)))))
                        (range (count words))))]
    (if-let [hit (and (initial? line a) (initial? line b)
                      (pair (s/join "" (mapv #(first (seq %)) words)) 15))]
      (conj hits hit) hits)))

(defn- word-prefix [line token prefix]
  ;; A word prefix beats every non-prefix by 65 before penalties,
  ;; and even the last word loses at most 10 (initials lose 15).
  (when-let [at (s/index-of line (str " " token))]
    (- prefix (min 10 (count (filterv seq (s/split (subs line 0 at) " ")))))))

(defn- extend-row [query [token chars prefix] offset [i text cursors code total _ line]]
  ;; Fixed shortcuts need not occur in the label. Keep partial shortcuts
  ;; out of the results but alive for the next key. A literal can span words.
  (if (and total (s/starts-with? line token))
    ;; A first-word prefix gets the maximum possible score. No token
    ;; contains whitespace, so this normalized prefix is also literal.
    [i text nil code total (+ total prefix 20) line]
    (let [size (count chars)
        literal (s/includes? text token)
        single (= 1 size)
        direct (when (and literal (not single)) (word-prefix line token prefix))
        ;; Leave cursors nil while the prefix wins. If the next edit breaks
        ;; it, restart from the whole line, not just the previously best word.
        hits (when (and (not single) (not direct) total (or literal
                                  (and (s/includes? text (last chars))
                                       (or (pos? offset) (s/includes? text (first chars))))))
               (loop [n (if cursors offset 0) hits cursors]
                 (cond
                   (= n size) hits
                   (zero? n) (recur 2 (begin line chars))
                   (empty? hits) []
                   :else (let [ch (nth chars n) edge? (contains? boundaries (nth chars (dec n)))]
                           (recur (inc n) (vec (keep #(advance % ch edge?) hits)))))))]
    (if (and total (or literal (seq hits)))
      (let [best (cond single (first-score line token)
                       direct direct
                       :else
                   (reduce (fn [value [_ score starts? penalty]]
                             (max value (- (if starts? prefix score) penalty)))
                           (if literal (* 10 size) -10000) hits))]
        [i text hits code total (+ total best (if literal 20 0)) line])
      (when (and (seq code) (s/starts-with? code query))
        [i text [] code nil nil])))))

(defn- ranked-hit [details ranking titles query wifi [i _ _ code _ score]]
  (let [exact (= code query)]
    (when (or exact score)
      (priority i exact wifi (nth details i) (get ranking i)
                (if exact 0 score) (nth titles i) query))))

(defn- titles [msg]
  ;; Fold once per page, not per surviving hit on every keystroke.
  (let [names (mapv second (nth msg 8))]
    (if (some #(s/includes? % "\n") names)
      (mapv fold names)
      (s/split (fold (s/join "\n" names)) "\n"))))

(def separators (into (disj spaces " " "\n") (seq "_:/›()[],")))

(defn- candidates [msg]
  ;; A newline inside a row is whitespace, never part of a token. Reserve
  ;; it as a row separator so normalization runs once for the whole page.
  ;; Keep punctuation in text for literal matches like SSIDs and paths.
  (let [labels (nth msg 3) fixed (nth msg 9)
        raw (s/join "\n" (mapv #(s/replace (str %1 " " %2) "\n" " ") labels (nth msg 4)))
        folded (fold raw)
        lines (reduce (fn [text ch] (s/replace text ch " ")) folded separators)
        texts (s/split folded "\n") words (s/split lines "\n")]
    (mapv (fn [i] [i (nth texts i) nil (nth fixed i) 0 0 (nth words i)]) (range (count labels)))))

(defn search [msg query previous]
  (let [trim #(drop-while (fn [c] (contains? spaces c)) %)
        chars (vec (reverse (trim (reverse (trim (seq (fold query)))))))
        q (s/join "" chars)
        terms (split-at-breaks chars spaces)
        more (and (seq (:query previous)) (s/starts-with? q (:query previous)))
        base (or (:base previous) (candidates msg))
        names (or (:titles previous) (titles msg))
        start (if more (:rows previous) base)
        rows (loop [n (if more (dec (:count previous)) 0)
                    offset (if more (:size previous) 0) rows start]
               (if (or (>= n (count terms)) (empty? rows)) rows
                 (let [term (compile-token (nth terms n))
                       hits (if (= offset (count (second term))) rows
                              (vec (keep #(extend-row q term offset %) rows)))]
                   (if (= (inc n) (count terms)) hits
                     ;; Freeze the completed token's score. Each new token
                     ;; starts at the beginning of each surviving label.
                     (recur (inc n) 0 (mapv (fn [[i t _ code _ score line]] [i t nil code score nil line]) hits))))))
        wifi (some #(= "wifi" (s/replace % "-" "")) terms)
        details (nth msg 8)
        ranking (get msg 14)
        ordered (sort (keep #(ranked-hit details ranking names q wifi %) rows))]
    {:query q :count (count terms) :size (count (seq (last terms)))
     :base base :titles names :rows rows :matches (mapv last (take 80 ordered))}))
