module fortsearch_german_words
    !! Parts of German compounds in their basic form, sorted, without the dots of
    !! ä, ö and ü and with ss for ß.
    implicit none
    private

    integer, parameter, public :: WORD_LENGTH = 15
    character(len=WORD_LENGTH), parameter :: PART_1(*) = [character(len=WORD_LENGTH) :: 'abbau', 'abend', 'abenteuer', 'abfall', &
        'abgabe', 'abgas', 'abgeordnete', 'abkommen', 'ablauf', 'abschluss', 'abschnitt', 'absicht', 'abstand', 'abstimmung', &
        'abteilung', 'abwasser', 'abwehr', 'achse', 'acker', 'adel', 'adler', 'adresse', 'affe', 'afrika', 'agentur', &
        'akademie', 'akte', 'aktie', 'aktion', 'aktivitat', 'alarm', 'alben', 'album', 'alkohol', 'alltag', 'alpen', 'altar', &
        'alter', 'alternative', 'altstadt', 'amateur', 'amerika', 'ammoniten', 'amt', 'analyse', 'anbau', 'anbieter', &
        'anderung', 'anfang', 'anfrage', 'angabe', 'angebot', 'angehorige', 'angriff', 'angst', 'anhang', 'animation', 'anlage', &
        'anleitung', 'annahme', 'ansatz', 'anschlag', 'anschluss', 'ansicht', 'anspruch', 'anstalt', 'anteil', 'antenne', &
        'antrag', 'antrieb', 'antwort', 'anwalt', 'anweisung', 'anwendung', 'anzahl', 'anzeige', 'apfel', 'apotheke', 'apparat', &
        'arbeit', 'arbeiter', 'arbeitgeber', 'arbeitnehmer', 'architektur', 'archiv', 'argument', 'arm', 'armee', 'artikel', &
        'artillerie', 'arzt', 'asche', 'asien', 'asphalt', 'assistent', 'atem', 'atom', 'attentat', 'aufbau', 'aufenthalt', &
        'auffuhrung', 'aufgabe', 'aufklarung', 'aufkommen', 'auflage', 'auflosung', 'aufnahme', 'aufsatz', 'aufsicht', &
        'aufstand', 'aufstieg', 'auftrag', 'auftritt', 'aufwand', 'aufzeichnung', 'aufzug', 'auge', 'ausbau', 'ausbildung', &
        'ausbruch', 'ausdruck', 'ausflug', 'ausgabe', 'ausgang', 'ausgleich', 'auskunft', 'ausland', 'ausnahme', 'ausrustung', &
        'aussage', 'ausschuss', 'aussicht', 'ausstattung', 'ausstellung', 'austausch', 'australien', 'ausubung', 'auswahl', &
        'ausweis', 'auto', 'autobahn', 'autonomie', 'autor', 'axt', 'bach', 'bachelor', 'backer', 'bad', 'bahn', 'bahnhof', &
        'balkan', 'balken', 'balkon', 'ball', 'ballett', 'band', 'bank', 'barock', 'bart', 'baseball', 'basis', 'basketball', &
        'batterie', 'bau', 'bauch', 'bauer', 'baum', 'bayern', 'beamte', 'beamter', 'bearbeitung', 'becher', 'becken', 'bedarf', &
        'bedeutung', 'bedienung', 'bedingung', 'bedurfnis', 'beere', 'befehl', 'befreiung', 'beginn', 'begriff', 'behandlung', &
        'behorde', 'bein', 'beispiel', 'beitrag', 'beitritt', 'bekampfung', 'bekleidung', 'belastung', 'beleuchtung', &
        'benutzer', 'benzin', 'beobachter', 'beobachtung', 'berater', 'beratung', 'berechnung', 'bereich', 'berg', 'bericht', &
        'beruf', 'besatzung', 'beschrankung', 'beschreibung', 'besetzung', 'besitz', 'besitzer', 'bestand', 'bestandteil', &
        'bestellung', 'bestimmung', 'besuch', 'besucher', 'beteiligung', 'beton', 'betrag', 'betreiber', 'betreuung', 'betrieb', &
        'betrug', 'bett', 'beute', 'bevolkerung', 'bewegung', 'beweis', 'bewertung', 'bewohner', 'bewusstsein', 'bezeichnung', &
        'beziehung', 'bezirk', 'bezug', 'bibel', 'bibliothek', 'biene', 'bier', 'bilanz', 'bild', 'bildschirm', 'bildung', &
        'bindung', 'binnen', 'biologie', 'birne', 'bischof', 'blase', 'blatt', 'blau', 'blech', 'blei', 'blick', 'blitz', &
        'block', 'blume', 'blut', 'boden', 'bogen', 'bohne', 'bohrung', 'bombe', 'boot', 'bord', 'borse', 'bote', 'botschaft', &
        'brand', 'brauch', 'brauerei', 'braut', 'breite', 'bremse', 'brennstoff', 'brett', 'brief', 'brille', 'bronze', 'brot', &
        'bruch', 'brucke', 'bruder', 'brunnen', 'brust', 'buch', 'bucher', 'bucherei', 'buchse', 'buchstabe', 'bude', 'buhne', &
        'bund', 'bundes', 'bundnis', 'burg', 'burger', 'buro', 'bus', 'busch', 'busse', 'butter', 'charakter', 'chef', 'chemie', &
        'china', 'chor', 'christ', 'chronik', 'club', 'code', 'computer', 'container', 'creme', 'dach', 'dame', 'damm', 'dampf', &
        'darlehen', 'darsteller', 'darstellung', 'datei', 'daten', 'datenbank', 'datum', 'dauer', 'daumen', 'debut', 'deck', &
        'decke', 'deckel', 'definition', 'demokratie', 'demonstration', 'denken', 'denkmal', 'design', 'deutsch', 'dialekt', &
        'dialog', 'dichte', 'dichter', 'dichtung', 'dieb', 'dienst', 'diesel', 'ding', 'dinosaurier', 'diplom', 'direktor', &
        'diskussion', 'distrikt', 'disziplin', 'division', 'doktor', 'dokument', 'dom', 'donau', 'donner', 'doppel', 'dorf', &
        'dose', 'drache', 'draht', 'drama', 'druck', 'drucker', 'duft', 'dunger', 'durchgang', 'durchmesser', 'durchschnitt', &
        'durst', 'dusche', 'ebene', 'ecke', 'edel', 'ehre', 'eiche', 'eier', 'eigen', 'eigenschaft', 'eigentum', 'eimer', &
        'einbau', 'einfluss', 'eingabe', 'eingang', 'einheit', 'einigung', 'einkauf', 'einkommen', 'einladung', 'einleitung', &
        'einnahme', 'einreise', 'einrichtung', 'einsatz', 'einstellung', 'einteilung', 'eintrag', 'eintritt', 'einwanderung', &
        'einwohner', 'einzel', 'eis', 'eisen', 'eisenbahn', 'eishockey', 'eiweiss', 'elektrode', 'elektronik', 'element', &
        'elite', 'eltern', 'emanzipation', 'empfang', 'empfanger', 'empfehlung', 'ende', 'energie', 'engel', 'england', 'enkel', &
        'entdeckung', 'ente', 'entfernung', 'entscheidung', 'entstehung', 'entwickler', 'entwicklung', 'entwurf', 'episode', &
        'epoche', 'erbe', 'erbse', 'erde', 'erdol', 'ereignis', 'erfahrung', 'erfinder', 'erfindung', 'erfolg', 'ergebnis', &
        'erhebung', 'erhohung', 'erholung', 'erinnerung', 'erkenntnis', 'erkennung', 'erklarung', 'erlaubnis', 'erlebnis', &
        'ermittlung', 'ernahrung', 'ernte', 'eroberung', 'eroffnung', 'ersatz', 'erscheinung', 'erwartung', 'erz', 'erzahlung', &
        'erzeugung', 'erziehung', 'esel', 'essen', 'essig', 'etage', 'eule', 'euro', 'europa', 'exekutive', 'expedition', &
        'experte', 'export', 'fabrik', 'fach', 'fachmann', 'faden', 'fahigkeit', 'fahne', 'fahrbahn', 'fahrer', 'fahrrad', &
        'fahrt', 'fahrzeug', 'faktor', 'fall', 'falte', 'familie', 'fang', 'farbe', 'farbung', 'farm', 'fass', 'fassade', &
        'fassung', 'feder', 'fehler', 'feier', 'feiertag', 'feind', 'feld', 'fell', 'fels', 'feminismus', 'fenster', 'ferien', &
        'fern', 'fernseh', 'fernsehen', 'fernseher', 'fertigung', 'fest', 'festival', 'festplatte', 'festung', 'fett', 'feuer', &
        'feuerwehr', 'fieber', 'figur', 'filiale', 'film', 'filter', 'finale', 'finanz', 'finger', 'firma', 'fisch', 'fischer', &
        'flache', 'flagge', 'flamme', 'flasche', 'fleck', 'fleisch', 'fliege', 'flossen', 'flotte', 'flucht', 'flug', 'flugel', &
        'flughafen', 'flugzeug', 'fluss', 'flussigkeit', 'flut', 'foderation', 'folge', 'folie', 'forderung', 'form', 'format', &
        'formel', 'forscher', 'forschung', 'forst', 'fortschritt', 'forum', 'fossil', 'foto', 'fracht', 'frage', 'fraktion', &
        'franken', 'franziskaner', 'frau', 'freiheit', 'freizeit', 'frequenz', 'freund', 'freundschaft', 'frieden', 'friedhof', &
        'friseur', 'frist', 'front', 'frosch', 'frost', 'frucht', 'fruhling', 'fruhstuck', 'fuhrer', 'fuhrung', 'fund', 'funk', &
        'funktion', 'furst', 'fuss', 'fussball', 'futter', 'gabel', 'galerie', 'gang', 'gans', 'garage', 'garten', 'gas', &
        'gast', 'gasthaus', 'gattung', 'gebaude', 'geber', 'gebet', 'gebiet', 'gebirge', 'gebrauch', 'gebuhr', 'geburt', &
        'geburtstag', 'gedachtnis', 'gedanke', 'gedicht', 'gefahr', 'gefangene', 'gefangnis', 'gefass', 'geflugel']
    character(len=WORD_LENGTH), parameter :: PART_2(*) = [character(len=WORD_LENGTH) :: 'gefuhl', 'gegend', 'gegenstand', &
        'gegenwart', 'gegner', 'gehalt', 'gehause', 'geheimnis', 'gehirn', 'geige', 'geist', 'gelande', 'geld', 'gelehrte', &
        'gelenk', 'gemalde', 'gemeinde', 'gemeinschaft', 'gemuse', 'genehmigung', 'general', 'generation', 'genossenschaft', &
        'genre', 'gepack', 'gerat', 'gerausch', 'gerechtigkeit', 'gericht', 'geruch', 'gerust', 'gesamt', 'gesang', 'geschaft', &
        'geschenk', 'geschichte', 'geschlecht', 'geschmack', 'geschoss', 'geschwindigkeit', 'gesellschaft', 'gesetz', &
        'gesetzgebung', 'gesicht', 'gesprach', 'gestalt', 'gestaltung', 'gestein', 'gesundheit', 'getranke', 'getreide', &
        'getriebe', 'gewalt', 'gewasser', 'gewebe', 'gewehr', 'gewerbe', 'gewerkschaft', 'gewicht', 'gewinn', 'gewitter', &
        'gewurz', 'gift', 'gipfel', 'gitarre', 'gitter', 'glas', 'glaube', 'gleichheit', 'gleichung', 'gleis', 'gletscher', &
        'glied', 'glocke', 'gluck', 'gold', 'golf', 'gott', 'gouverneur', 'grab', 'grad', 'graf', 'granate', 'gras', 'gremium', &
        'grenze', 'griff', 'grippe', 'gross', 'grosse', 'grube', 'grund', 'grundlage', 'grundstuck', 'grundung', 'gruppe', &
        'gummi', 'gurke', 'gurt', 'gurtel', 'guss', 'guter', 'gymnasium', 'haar', 'hafen', 'hagel', 'hahn', 'haie', 'haken', &
        'halfte', 'halle', 'hals', 'halt', 'haltestelle', 'haltung', 'hammer', 'hand', 'handel', 'handler', 'handlung', &
        'handschuh', 'handwerk', 'handwerker', 'hang', 'hase', 'haupt', 'hauptstadt', 'haus', 'haushalt', 'haut', 'hebel', &
        'heer', 'heft', 'heil', 'heim', 'heimat', 'heizung', 'held', 'helfer', 'helm', 'hemd', 'herbst', 'herd', 'herkunft', &
        'herr', 'herrschaft', 'hersteller', 'herstellung', 'herz', 'herzog', 'heu', 'hilfe', 'himmel', 'hintergrund', 'hirsch', &
        'hirte', 'historiker', 'hitze', 'hobby', 'hochschule', 'hochzeit', 'hof', 'hohe', 'hoheit', 'hohle', 'holz', 'honig', &
        'horer', 'horn', 'hose', 'hotel', 'hufte', 'hugel', 'huhn', 'hulle', 'hund', 'hunger', 'husten', 'hut', 'hutte', &
        'hymne', 'ideal', 'idee', 'identitat', 'immobilie', 'impfstoff', 'impfung', 'import', 'index', 'indien', 'industrie', &
        'infanterie', 'infektion', 'information', 'infrastruktur', 'ingenieur', 'inhalt', 'initiative', 'inland', 'innen', &
        'insekt', 'insel', 'institut', 'instrument', 'integral', 'interesse', 'internet', 'investition', 'ionen', 'irland', &
        'isolierung', 'jacke', 'jagd', 'jager', 'jahr', 'jahrhundert', 'jazz', 'journalist', 'jubilaum', 'juden', 'jugend', &
        'junge', 'junior', 'jurist', 'justiz', 'kabel', 'kabine', 'kabinett', 'kaffee', 'kafig', 'kaiser', 'kakao', 'kalender', &
        'kalk', 'kalt', 'kalte', 'kamera', 'kamin', 'kamm', 'kammer', 'kampf', 'kanal', 'kandidat', 'kanne', 'kanone', 'kante', &
        'kanton', 'kanzlei', 'kanzler', 'kapazitat', 'kapelle', 'kapital', 'kapitan', 'kapitel', 'kappe', 'kardinal', &
        'karriere', 'karte', 'kartoffel', 'karton', 'kase', 'kasse', 'kasten', 'katalog', 'katastrophe', 'kategorie', 'kater', &
        'kathedrale', 'katze', 'kauf', 'kaufer', 'kaufmann', 'kegel', 'keks', 'keller', 'kellner', 'kenntnis', 'kennzeichen', &
        'kern', 'kernkraft', 'kerze', 'kessel', 'kette', 'kiefer', 'kilo', 'kilometer', 'kind', 'kinder', 'kino', 'kirche', &
        'kirsche', 'kiste', 'klage', 'klang', 'klappe', 'klasse', 'klavier', 'kleid', 'kleider', 'kleidung', 'klima', 'klinge', &
        'klinik', 'kloster', 'klub', 'knabe', 'knie', 'knochen', 'knopf', 'knoten', 'koalition', 'koch', 'koffer', 'kohl', &
        'kohle', 'kolben', 'kollege', 'kolonie', 'kombination', 'komitee', 'kommando', 'kommission', 'kommunikation', 'komodie', &
        'kompatibel', 'kompetenz', 'komplex', 'komposition', 'konferenz', 'konflikt', 'kongress', 'konig', 'konigin', &
        'konkurrenz', 'konstruktion', 'konsulat', 'konsum', 'kontakt', 'kontinent', 'konto', 'kontrolle', 'konzentration', &
        'konzept', 'konzern', 'konzert', 'kooperation', 'kopf', 'kopie', 'korb', 'korn', 'korper', 'kosmetik', 'kosten', &
        'kraft', 'kraftwerk', 'kragen', 'kran', 'kranken', 'krankenhaus', 'krankheit', 'kraut', 'krebs', 'kredit', 'kreis', &
        'kreuz', 'kreuzung', 'krieg', 'krieger', 'krimi', 'krippe', 'krise', 'kritik', 'krokodil', 'krone', 'kruste', 'kuche', &
        'kuchen', 'kugel', 'kuh', 'kuhl', 'kuhlschrank', 'kuhlung', 'kult', 'kultur', 'kunde', 'kunst', 'kunstler', &
        'kunststoff', 'kupfer', 'kuppel', 'kurs', 'kurve', 'kurz', 'kuste', 'labor', 'lack', 'laden', 'ladung', 'lage', 'lager', &
        'lampe', 'land', 'lander', 'landschaft', 'landwirtschaft', 'larm', 'latein', 'lateinisch', 'lauf', 'laufer', 'laufwerk', &
        'laune', 'lautsprecher', 'lawine', 'leben', 'lebensmittel', 'leber', 'leder', 'leergut', 'lehre', 'lehrer', 'lehrerin', &
        'lehrgang', 'leib', 'leiche', 'leichtigkeit', 'leim', 'leine', 'leinwand', 'leistung', 'leiter', 'leitung', 'lektion', &
        'leser', 'leute', 'licht', 'liebe', 'lied', 'lieferant', 'lieferung', 'liege', 'liga', 'linie', 'linse', 'lippe', &
        'liste', 'liter', 'literatur', 'lizenz', 'loch', 'locke', 'loffel', 'logik', 'logo', 'lohn', 'lokal', 'lokomotive', &
        'losung', 'lowe', 'luft', 'luge', 'lunge', 'lust', 'luxus', 'macht', 'madchen', 'magazin', 'magen', 'magnet', &
        'mahlzeit', 'mais', 'makler', 'maler', 'malerei', 'management', 'mandat', 'mangel', 'mann', 'manner', 'mannschaft', &
        'mantel', 'marine', 'marke', 'marketing', 'markt', 'marmor', 'marsch', 'maschine', 'maske', 'mass', 'masse', &
        'massnahme', 'material', 'mathematik', 'matratze', 'matte', 'mauer', 'maus', 'medaille', 'medien', 'medikament', &
        'medizin', 'meer', 'mehl', 'mehrheit', 'meile', 'meinung', 'meister', 'meisterschaft', 'meldung', 'melodie', 'menge', &
        'mensch', 'menschen', 'merkmal', 'messe', 'messer', 'messung', 'metall', 'meteorologie', 'methode', 'metzger', 'miete', &
        'mieter', 'migration', 'mikrofon', 'mikroskop', 'milch', 'militar', 'milliarde', 'million', 'minderheit', 'mineral', &
        'minister', 'ministerium', 'minute', 'mischung', 'missbrauch', 'mission', 'mitarbeiter', 'mitglied', 'mittag', 'mitte', &
        'mitteilung', 'mittel', 'mobel', 'mobil', 'mode', 'modell', 'moderator', 'modus', 'moglichkeit', 'monarchie', 'monat', &
        'monch', 'mond', 'monopol', 'montage', 'moor', 'moos', 'moral', 'mord', 'morder', 'morgen', 'motor', 'motorrad', 'mowe', &
        'mucke', 'muhle', 'mull', 'mund', 'mundung', 'munze', 'museum', 'musical', 'musik', 'musiker', 'muskel', 'muster', &
        'mutter', 'mutze', 'nachbar', 'nachfolge', 'nachfrage', 'nachmittag', 'nachricht', 'nacht', 'nachweis', 'nachwuchs', &
        'nadel', 'nagel', 'nahrung', 'nahrungsmittel', 'name', 'nase', 'national', 'natur', 'nebel', 'neckar', 'neffe', 'nest', &
        'netz', 'netzwerk', 'neubau', 'niederlage', 'niederlassung', 'niederschlag', 'niere', 'niveau', 'nord', 'nordatlantik', &
        'norden', 'norm', 'not', 'note', 'notiz', 'nudel', 'nummer', 'nuss', 'nutzer']
    character(len=WORD_LENGTH), parameter :: PART_3(*) = [character(len=WORD_LENGTH) :: 'nutzung', 'oberflache', 'oberhaupt', &
        'oberst', 'objekt', 'obst', 'ofen', 'offizier', 'offnung', 'ohr', 'olympia', 'onkel', 'oper', 'operation', 'opfer', &
        'opposition', 'optik', 'orange', 'orchester', 'orden', 'ordner', 'ordnung', 'organ', 'organisation', 'orgel', &
        'orientierung', 'original', 'ort', 'ost', 'osten', 'oster', 'ozean', 'paar', 'packung', 'padagogik', 'paket', 'palast', &
        'panne', 'panzer', 'papagei', 'papier', 'pappel', 'paradies', 'park', 'parkplatz', 'parlament', 'partei', 'partie', &
        'partner', 'pass', 'passage', 'passagier', 'passwort', 'pate', 'patent', 'patient', 'pause', 'pazifik', 'pech', 'pelz', &
        'pension', 'periode', 'perser', 'person', 'personal', 'perspektive', 'pfad', 'pfand', 'pfanne', 'pfarrer', 'pfeffer', &
        'pfeife', 'pfeil', 'pferd', 'pferde', 'pflanze', 'pflanzen', 'pflaster', 'pflege', 'pflicht', 'phase', 'philosophie', &
        'physik', 'pilger', 'pilot', 'pilz', 'pinsel', 'pionier', 'pirat', 'pixel', 'plan', 'planet', 'planung', 'plastik', &
        'platin', 'platte', 'platz', 'platzierung', 'pocken', 'pokal', 'politik', 'politiker', 'polizei', 'polizist', 'portal', &
        'portion', 'position', 'post', 'posten', 'prasenz', 'prasident', 'praxis', 'predigt', 'preis', 'premiere', 'presse', &
        'priester', 'prinz', 'prinzip', 'privat', 'probe', 'problem', 'produkt', 'produktion', 'produzent', 'professor', &
        'profi', 'profil', 'programm', 'programmierung', 'projekt', 'propaganda', 'protest', 'protokoll', 'provinz', 'prozent', &
        'prozess', 'prufung', 'psychologie', 'publikum', 'puls', 'pulver', 'pumpe', 'punkt', 'puppe', 'putz', 'pyramide', &
        'quadrat', 'qualifikation', 'qualitat', 'quartier', 'quelle', 'querschnitt', 'quittung', 'quote', 'rabatt', 'rad', &
        'radio', 'rahmen', 'rakete', 'rand', 'rang', 'rasen', 'rat', 'rathaus', 'ratte', 'raub', 'rauber', 'rauch', 'raum', &
        'reaktion', 'reaktor', 'realschule', 'rechner', 'rechnung', 'recht', 'redaktion', 'rede', 'redner', 'reform', 'regal', &
        'regel', 'regelung', 'regen', 'reggae', 'regie', 'regierung', 'regiment', 'region', 'register', 'reich', 'reife', &
        'reifen', 'reihe', 'reihenfolge', 'reinigung', 'reis', 'reise', 'reiter', 'rekord', 'religion', 'rennen', 'rente', &
        'reparatur', 'republik', 'reservat', 'reserve', 'residenz', 'rest', 'restaurant', 'rettung', 'revolution', 'rezept', &
        'rhein', 'richter', 'richtlinie', 'richtung', 'riese', 'rind', 'rinder', 'ring', 'rinne', 'risiko', 'riss', 'ritter', &
        'rock', 'roggen', 'rohr', 'rohstoff', 'rolle', 'roman', 'rose', 'rost', 'route', 'rucken', 'ruckgang', 'ruder', 'ruf', &
        'ruhe', 'rumpf', 'runde', 'rundfunk', 'russland', 'saal', 'saat', 'sache', 'sack', 'saft', 'sage', 'sahne', 'saison', &
        'salat', 'salbe', 'salon', 'salz', 'sammler', 'sammlung', 'sand', 'sanger', 'sangerin', 'sarg', 'satellit', 'satz', &
        'sauce', 'sauerstoff', 'saugetiere', 'saule', 'schach', 'schacht', 'schadel', 'schaden', 'schaf', 'schafer', 'schale', &
        'schall', 'schalter', 'schaltung', 'scham', 'schatten', 'schatz', 'schau', 'schaufel', 'schaum', 'scheibe', 'schein', &
        'schenkel', 'schere', 'scherz', 'scheune', 'schicht', 'schicksal', 'schiene', 'schiff', 'schild', 'schimmel', &
        'schinken', 'schirm', 'schlacht', 'schlaf', 'schlag', 'schlager', 'schlamm', 'schlange', 'schlauch', 'schleife', &
        'schleuse', 'schlitten', 'schloss', 'schlucht', 'schluck', 'schluss', 'schlussel', 'schmerz', 'schmetterling', &
        'schmied', 'schmiede', 'schmuck', 'schmutz', 'schnabel', 'schnaps', 'schnecke', 'schnee', 'schneider', 'schnell', &
        'schnitt', 'schnittstelle', 'schnur', 'schokolade', 'schonheit', 'schopfung', 'schrank', 'schraube', 'schrei', &
        'schreiben', 'schreiber', 'schrift', 'schriftsteller', 'schritt', 'schrott', 'schublade', 'schuh', 'schul', 'schuld', &
        'schule', 'schuler', 'schulter', 'schuppe', 'schuss', 'schussel', 'schutt', 'schutz', 'schwager', 'schwanz', 'schwarm', &
        'schwefel', 'schwein', 'schweine', 'schweiss', 'schweiz', 'schwelle', 'schwerpunkt', 'schwert', 'schwester', &
        'schwimmbad', 'schwindel', 'schwingung', 'see', 'seele', 'segel', 'segment', 'sehnsucht', 'seide', 'seife', 'seil', &
        'seite', 'sekretar', 'sektor', 'sekunde', 'selbst', 'semester', 'seminar', 'senat', 'sender', 'sendung', 'senf', &
        'sensor', 'serie', 'server', 'service', 'sessel', 'sicherheit', 'sicherung', 'sicht', 'sieb', 'siedlung', 'sieg', &
        'siegel', 'sieger', 'signal', 'silber', 'sinn', 'sirup', 'sitte', 'situation', 'sitz', 'sitzung', 'skelett', 'skizze', &
        'sklave', 'skulptur', 'socke', 'soda', 'sofa', 'software', 'sohn', 'soldat', 'sommer', 'sonde', 'sonder', 'song', &
        'sonne', 'sorge', 'sorte', 'soziologie', 'spalt', 'spalte', 'spannung', 'sparkasse', 'spass', 'speck', 'speicher', &
        'speise', 'spektrum', 'sperre', 'spezial', 'spiegel', 'spiel', 'spieler', 'spielerin', 'spielzeug', 'spinat', 'spinne', &
        'spion', 'spirale', 'spitze', 'splitter', 'sport', 'sportart', 'sportler', 'sprache', 'sprecher', 'sprechung', &
        'sprengstoff', 'springer', 'spritze', 'sprudel', 'sprung', 'spule', 'spur', 'staat', 'stab', 'stabilitat', 'stadion', &
        'stadt', 'stadte', 'staffel', 'stahl', 'stall', 'stamm', 'stand', 'standard', 'standort', 'star', 'stark', 'starke', &
        'start', 'station', 'statistik', 'statte', 'statue', 'status', 'stau', 'staub', 'stecker', 'stein', 'steinbruch', &
        'stelle', 'stellung', 'stempel', 'stern', 'steuer', 'steuerung', 'stich', 'stiefel', 'stiel', 'stier', 'stift', &
        'stiftung', 'stil', 'stille', 'stimme', 'stimmung', 'stipendien', 'stirn', 'stoff', 'stollen', 'storch', 'storung', &
        'stoss', 'strafe', 'straftat', 'strahl', 'strahlung', 'strand', 'strasse', 'strategie', 'strauch', 'strauss', 'strecke', &
        'streich', 'streifen', 'streik', 'streit', 'stress', 'strich', 'strick', 'stroh', 'strom', 'stromung', 'struktur', &
        'strumpf', 'stube', 'stuck', 'student', 'studie', 'studio', 'studium', 'stufe', 'stuhl', 'stunde', 'sturm', 'sturz', &
        'stutze', 'subjekt', 'subvention', 'suche', 'sucht', 'sud', 'suden', 'summe', 'sumpf', 'sunde', 'suppe', 'surf', &
        'susswasser', 'symbol', 'symptom', 'system', 'szene', 'tabak', 'tabelle', 'tablette', 'tafel', 'tag', 'tagung', &
        'taktik', 'tal', 'talent', 'tank', 'tanne', 'tante', 'tanz', 'tanzer', 'tapete', 'tasche', 'tasse', 'tastatur', 'taste', &
        'tatigkeit', 'tatsache', 'taube', 'taufe', 'tausch', 'taxi', 'team', 'technik', 'technologie', 'tee', 'teich', 'teig', &
        'teil', 'teilchen', 'teilnahme', 'teilnehmer', 'teilung', 'telefon', 'teller', 'tempel', 'temperatur', 'tempo', &
        'tendenz', 'tennis', 'teppich', 'termin', 'terrasse', 'terrier', 'territorium', 'terror', 'test', 'teufel', 'text', &
        'theater', 'thema', 'themen', 'theologie', 'theorie', 'therapie', 'thermometer', 'thron', 'tiefe']
    character(len=WORD_LENGTH), parameter :: PART_4(*) = [character(len=WORD_LENGTH) :: 'tier', 'tinte', 'tipp', 'tisch', &
        'titel', 'tochter', 'tod', 'toilette', 'tomate', 'ton', 'topf', 'tor', 'torte', 'tour', 'tourismus', 'tourist', &
        'tournee', 'tracht', 'tradition', 'trager', 'trainer', 'training', 'transport', 'trasse', 'traube', 'trauer', 'traum', &
        'treffen', 'treiber', 'trend', 'trennung', 'treppe', 'tribune', 'trick', 'trieb', 'trikot', 'trinkwasser', 'tritt', &
        'trocken', 'trommel', 'tropfen', 'trost', 'truppe', 'tsunami', 'tuch', 'tugend', 'tumor', 'tunnel', 'tur', 'turm', &
        'turnier', 'tute', 'typ', 'ubergang', 'uberschrift', 'ubersetzer', 'ubersetzung', 'ubersicht', 'ubertragung', &
        'uberwachung', 'ubung', 'ufer', 'uhr', 'umfang', 'umfrage', 'umgebung', 'umsatz', 'umwelt', 'unfall', 'ungluck', &
        'uniform', 'union', 'universitat', 'unkraut', 'unterhalt', 'unterhaltung', 'unterkunft', 'unterlage', 'unternehmen', &
        'unternehmer', 'unterricht', 'unterschied', 'unterschrift', 'unterstutzung', 'untersuchung', 'urkunde', 'urlaub', &
        'ursache', 'ursprung', 'urteil', 'vakuum', 'variante', 'vase', 'vater', 'vegetation', 'ventil', 'veranstaltung', &
        'verantwortung', 'verarbeitung', 'verband', 'verbindung', 'verbot', 'verbrauch', 'verbraucher', 'verbrechen', &
        'verbrecher', 'verbreitung', 'verbund', 'verdacht', 'verein', 'vereinigung', 'verfahren', 'verfassung', 'verfilmung', &
        'verfolgung', 'vergangenheit', 'vergleich', 'vergnugen', 'verhalten', 'verhaltnis', 'verhandlung', 'verkauf', &
        'verkaufer', 'verkehr', 'verlag', 'verlauf', 'verleihung', 'verletzung', 'verlust', 'vermittlung', 'vermogen', &
        'verordnung', 'verpackung', 'verrat', 'versammlung', 'versand', 'versicherung', 'version', 'versorgung', 'versprechen', &
        'verstand', 'verstandnis', 'versuch', 'verteidiger', 'verteidigung', 'verteilung', 'vertrag', 'vertrauen', 'vertreter', &
        'vertretung', 'vertrieb', 'verwaltung', 'verwandtschaft', 'verwendung', 'verzeichnis', 'video', 'vieh', 'viertel', &
        'viren', 'virus', 'vogel', 'volk', 'volker', 'volks', 'volumen', 'vorbereitung', 'vorbild', 'vorder', 'vorgang', &
        'vorhang', 'vorlage', 'vorrat', 'vorschlag', 'vorsitz', 'vorsorge', 'vorstand', 'vorstellung', 'vorteil', 'vortrag', &
        'vortrieb', 'vulkan', 'waage', 'wache', 'wachs', 'wachstum', 'wachter', 'waffe', 'wagen', 'wahl', 'wahler', 'wahrheit', &
        'wahrung', 'wald', 'walze', 'wand', 'wandel', 'wanderung', 'wange', 'wanne', 'wappen', 'ware', 'waren', 'warme', &
        'warnung', 'wartung', 'wasche', 'waschmaschine', 'wasser', 'wasserstoff', 'watte', 'wechsel', 'weg', 'weide', &
        'weihnacht', 'weihnachten', 'weihnachts', 'wein', 'weisheit', 'weizen', 'welle', 'welt', 'weltcup', 'weltkrieg', &
        'wende', 'werbung', 'werk', 'werkstatt', 'werkzeug', 'wert', 'wertung', 'wesen', 'wespe', 'west', 'weste', 'westen', &
        'wettbewerb', 'wetter', 'wettkampf', 'widerstand', 'wiese', 'wild', 'wille', 'wind', 'winkel', 'winter', 'wirbel', &
        'wirkung', 'wirt', 'wirtschaft', 'wissen', 'wissenschaft', 'wissenschaftler', 'witz', 'woche', 'wochen', 'wohl', 'wohn', &
        'wohnung', 'wolf', 'wolke', 'wolle', 'wort', 'worter', 'worterbuch', 'wunde', 'wunder', 'wunsch', 'wurf', 'wurfel', &
        'wurm', 'wurst', 'wurzel', 'wuste', 'zahl', 'zahler', 'zahlung', 'zahn', 'zange', 'zauber', 'zaun', 'zehe', 'zeichen', &
        'zeichner', 'zeichnung', 'zeile', 'zeit', 'zeitpunkt', 'zeitraum', 'zeitschrift', 'zeitung', 'zelle', 'zelt', 'zement', &
        'zentral', 'zentrum', 'zeuge', 'zeugnis', 'ziege', 'ziegel', 'ziel', 'zimmer', 'zink', 'zinn', 'zins', 'zirkus', &
        'zitat', 'zitrone', 'zoll', 'zone', 'zopf', 'zucht', 'zucker', 'zufall', 'zug', 'zugang', 'zugehorigkeit', 'zukunft', &
        'zulassung', 'zunahme', 'zunge', 'zusammenarbeit', 'zusammenhang', 'zusatz', 'zuschauer', 'zustand', 'zutat', 'zweck', &
        'zweifel', 'zweig', 'zweit', 'zwiebel', 'zwilling', 'zylinder']
    character(len=WORD_LENGTH), parameter, public :: GERMAN_WORDS(*) = [PART_1, PART_2, PART_3, PART_4]

end module fortsearch_german_words
