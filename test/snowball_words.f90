module snowball_words
    !! Words and their stems from the vocabulary that Snowball publishes with
    !! its algorithms, github.com/snowballstem/snowball-data, version 3.2.
    !! `test_analysis FOLDER` compares the whole of it.
    implicit none
    public

    character(len=48), parameter :: ENGLISH_PAIRS(*) = [character(len=48) :: &
        'usest usest', 'kings king', 'pinse pins', 'dodged dodg', 'beaming beam', 'images imag', 'privy privi', &
        'arbiter arbit', 'sadly sad', 'taxation taxat', 'sadness sad', 'adulation adul', 'odorous odor', 'literal liter', &
        'uncapable uncap', 'dowagers dowag', 'navigate navig', 'agility agil', 'awnings awn', 'separated separ', 'moped mope', &
        'eruptions erupt', 'coming come', 'indecent indec', 'manful man', 'botanic botan', 'imitations imit', 'sedative sedat', &
        'atoll atol', 'amorously amor', 'animating anim', 'allayment allay', 'gaspingly gasp', 'opulence opul', &
        'elegance eleg', 'umbilical umbil', 'ordinant ordin', 'prying pri', 'densely dens', 'liberally liber', 'awfully aw', &
        'decorates decor', 'visibly visibl', 'amusement amus', 'pitted pit', 'devilled devil', 'amicably amic', &
        'idiotically idiot', 'fatting fat', 'inanities inan', 'mindedly mind', 'obediently obedi', 'irascible irasc', &
        'dipped dip', 'amendments amend', 'popping pop', 'looseness loos', 'urinals urin', 'empowered empow', &
        'cutaneous cutan', 'opulency opul', 'revelling revel', 'accurately accur', 'operative oper', 'evasively evas', &
        'utilize util', 'cynicism cynic', 'amusements amus', 'annoyances annoy', 'idolized idol', 'agonizing agon', &
        'elephants eleph', 'usefulness use', 'jarred jar', 'opponents oppon', 'evidences evid', 'conning con', &
        'delivering deliv', 'imitator imit', 'pegged peg', 'savings save', 'inequality inequ', 'begging beg', 'marring mar', &
        'edification edif', 'atolls atol', 'exotics exot', 'covetousness covet', 'immoveable immov', 'easeful eas', &
        'padding pad', 'pinned pin', 'illnesses ill', 'elegancy eleg', 'marys mari', 'inability inabl', 'ologies olog', &
        'robbed rob', 'padded pad', 'elegantly eleg', 'nobbing nob', 'emotional emot', 'amicability amic', 'dimming dim', &
        'evasiveness evas', 'dimmed dim', 'indelibly indel', 'occasioned occas', 'fugitives fugit', 'additionally addit', &
        'engineer engin', 'outrageously outrag', 'orator orat', 'puffed puf', 'reveller revel', 'azingly aze', &
        'agitators agit', 'irascibility irasc', 'venereal vener', 'revellers revel', 'puffing puf', 'eradicate erad', &
        'hatreds hatr', 'anadeers anad', 'appellation appel', 'singeing sing', 'idolizes idol', 'exigencies exig', &
        'ramifications ramif', 'geologist geolog', 'skis ski', 'skies sky', 'dying die', 'news news', 'proceed proceed', &
        'inning inning', 'generously generous', 'communism communism', 'y y', 'yes yes', 'boyish boyish', 'agreed agre', &
        'hopping hop', 'hoping hope', 'pasted paste', 'bias bias', 'internal internal', 'cry cri', 'by by', 'say say', &
        'employed employ']

    character(len=48), parameter :: GERMAN_PAIRS(*) = [character(len=48) :: &
        'lauft lauft', 'hosen hos', 'suche such', 'galler gall', 'hundes hund', 'zumutung zumut', 'marks mark', 'bauet bau', &
        'neuern neu', 'ihrem ihr', 'seltenen selt', 'umgebungen umgeb', 'ablesend ables', 'regens reg', 'endete end', &
        'madln madl', 'dickeren dick', 'brokatene brokat', 'erkennenden erkenn', 'notwendig notwend', 'erledigen erled', &
        'bestehende besteh', 'beweglich beweg', 'paters pat', 'betteten bett', 'nimmst nimm', 'unsere uns', 'mitaß mitass', &
        'ewigkeit ewig', 'abzuwischen abzuw', 'unruhige unruh', 'sechsten sech', 'stoßen stoss', 'angeblichen angeb', &
        'empirisch empir', 'satirische satir', 'dienste dien', 'gedeihliche gedeih', 'trockener trock', 'unsinnigkeit unsinn', &
        'diogenes diog', 'sehest seh', 'offenheit off', 'gießt giesst', 'gewaltiger gewalt', 'faseriges faser', &
        'ritterlichkeit ritter', 'inneres inn', 'gerät gerat', 'gewissheit gewiss', 'erwachender erwach', 'engerer eng', &
        'neuesten neu', 'neueste neu', 'behaglicher behag', 'führt fuhrt', 'mücken muck', 'ordentliches ordent', &
        'bayerischer bayer', 'leiterin leit', 'zuführen zufuhr', 'beruhigung beruh', 'kanonik kanon', 'rückt ruckt', &
        'lügen lug', 'wände wand', 'umgehendes umgeh', 'trüge trug', 'wildnisse wildnis', 'hängen hang', 'lücke luck', &
        'länge lang', 'fängt fangt', 'stört stort', 'ewigkeiten ewig', 'bloße bloss', 'bünde bund', 'nacketes nack', &
        'zünden zund', 'nüsse nuss', 'widerlich wid', 'anlügt anlugt', 'unmässig unmass', 'dafür dafur', 'führte fuhrt', &
        'trägt tragt', 'stück stuck', 'hören hor', 'nässe nass', 'bäume baum', 'widerlichen wid', 'köpfe kopf', &
        'offenem off', 'sechster sech', 'abwärts abwart', 'bäche bach', 'inwendigsten inwend', 'mögen mog', 'müssen muss', &
        'empirisches empir', 'geometer geom', 'nüber nub', 'erlebnissen erlebnis', 'währt wahrt', 'küche kuch', &
        'kräfte kraft', 'räumen raum', 'dienstes dien', 'tönen ton', 'wählt wahlt', 'innerem inn', 'träge trag', &
        'unstäte unstat', 'bückte buckt', 'länger lang', 'unsinnigkeiten unsinn', 'samuel samul', 'türen tur', &
        'mützen mutz', 'drückten druckt', 'füllen full', 'hüten hut', 'nütze nutz', 'büste bust', 'quält qualt', &
        'eigenheiten eig', 'sphäre sphar', 'läuft lauft', 'anständigen anstand', 'berührung beruhr']

end module snowball_words
