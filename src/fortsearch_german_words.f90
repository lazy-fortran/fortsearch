module fortsearch_german_words
    !! Parts of German compounds in their basic form, sorted, without the dots of
    !! ä, ö and ü and with ss for ß.
    implicit none
    private

    integer, parameter, public :: WORD_LENGTH = 15
    character(len=WORD_LENGTH), parameter :: PART_1(*) = [character(len=WORD_LENGTH) :: 'abbau', 'abend', 'abfall', 'abgabe', &
        'abgas', 'ablauf', 'abschluss', 'abschnitt', 'absicht', 'abstand', 'abteilung', 'abwasser', 'abwehr', 'achse', 'acker', &
        'adresse', 'affe', 'agentur', 'akademie', 'akte', 'aktie', 'aktion', 'alarm', 'alkohol', 'alltag', 'alpen', 'alter', &
        'altstadt', 'amt', 'analyse', 'anbau', 'anbieter', 'anfang', 'anfrage', 'angebot', 'angst', 'anhang', 'anlage', &
        'anleitung', 'annahme', 'anschluss', 'ansicht', 'anspruch', 'antenne', 'antrag', 'antrieb', 'antwort', 'anwalt', &
        'anweisung', 'anwendung', 'anzahl', 'anzeige', 'apfel', 'apotheke', 'apparat', 'arbeit', 'arbeiter', 'arbeitgeber', &
        'arbeitnehmer', 'archiv', 'argument', 'arm', 'armee', 'artikel', 'arzt', 'asche', 'asphalt', 'atem', 'atom', 'aufbau', &
        'aufgabe', 'aufklarung', 'auflage', 'aufnahme', 'aufsatz', 'aufsicht', 'auftrag', 'auftritt', 'aufwand', 'aufzug', &
        'auge', 'ausbau', 'ausbildung', 'ausdruck', 'ausflug', 'ausgabe', 'ausgang', 'auskunft', 'ausland', 'ausnahme', &
        'ausrustung', 'ausschuss', 'aussicht', 'ausstattung', 'ausstellung', 'austausch', 'auswahl', 'ausweis', 'auto', &
        'autobahn', 'autor', 'axt', 'bach', 'backer', 'bad', 'bahn', 'bahnhof', 'balken', 'balkon', 'ball', 'band', 'bank', &
        'bart', 'basis', 'batterie', 'bau', 'bauch', 'bauer', 'baum', 'beamter', 'bearbeitung', 'becher', 'becken', 'bedarf', &
        'bedeutung', 'bedienung', 'bedingung', 'bedurfnis', 'beere', 'befehl', 'begriff', 'behandlung', 'behorde', 'bein', &
        'beispiel', 'beitrag', 'bekleidung', 'belastung', 'beleuchtung', 'benutzer', 'benzin', 'beobachtung', 'beratung', &
        'berechnung', 'bereich', 'berg', 'bericht', 'beruf', 'beschreibung', 'besitz', 'besitzer', 'bestand', 'bestandteil', &
        'bestellung', 'bestimmung', 'besuch', 'besucher', 'betrag', 'betreiber', 'betreuung', 'betrieb', 'betrug', 'bett', &
        'bevolkerung', 'bewegung', 'beweis', 'bewertung', 'bezirk', 'bezug', 'bibel', 'bibliothek', 'biene', 'bier', 'bilanz', &
        'bild', 'bildschirm', 'bildung', 'bindung', 'binnen', 'biologie', 'birne', 'blase', 'blatt', 'blech', 'blei', 'blick', &
        'blitz', 'block', 'blume', 'blut', 'boden', 'bogen', 'bohne', 'bohrung', 'boot', 'bord', 'borse', 'bote', 'brand', &
        'brauch', 'brauerei', 'braut', 'breite', 'bremse', 'brennstoff', 'brett', 'brief', 'brille', 'brot', 'bruch', 'brucke', &
        'bruder', 'brunnen', 'brust', 'buch', 'bucher', 'bucherei', 'buchse', 'buchstabe', 'bude', 'buhne', 'bund', 'bundes', &
        'bundnis', 'burg', 'burger', 'buro', 'bus', 'busch', 'butter', 'chef', 'chemie', 'chor', 'chronik', 'code', 'computer', &
        'creme', 'dach', 'dame', 'dampf', 'darlehen', 'darstellung', 'datei', 'daten', 'datenbank', 'datum', 'dauer', 'daumen', &
        'deck', 'decke', 'deckel', 'demokratie', 'denken', 'denkmal', 'deutsch', 'dichte', 'dichter', 'dichtung', 'dieb', &
        'dienst', 'diesel', 'ding', 'diplom', 'direktor', 'disziplin', 'doktor', 'dokument', 'dom', 'donau', 'donner', 'dorf', &
        'dose', 'drache', 'draht', 'druck', 'drucker', 'duft', 'dunger', 'durchgang', 'durchmesser', 'durchschnitt', 'durst', &
        'dusche', 'ebene', 'ecke', 'edel', 'ehre', 'eiche', 'eigen', 'eigenschaft', 'eimer', 'einbau', 'einfluss', 'eingabe', &
        'eingang', 'einheit', 'einkauf', 'einkommen', 'einladung', 'einleitung', 'einrichtung', 'einsatz', 'einstellung', &
        'eintrag', 'eintritt', 'einwohner', 'einzel', 'eis', 'eisen', 'eisenbahn', 'eiweiss', 'elektronik', 'element', 'eltern', &
        'empfang', 'empfanger', 'empfehlung', 'ende', 'energie', 'engel', 'enkel', 'ente', 'entfernung', 'entscheidung', &
        'entwickler', 'entwicklung', 'entwurf', 'erbe', 'erbse', 'erde', 'ereignis', 'erfahrung', 'erfinder', 'erfindung', &
        'erfolg', 'ergebnis', 'erhohung', 'erkennung', 'erklarung', 'erlaubnis', 'ernahrung', 'ernte', 'ersatz', 'erscheinung', &
        'erwartung', 'erz', 'erzahlung', 'erzeugung', 'erziehung', 'esel', 'essen', 'essig', 'etage', 'eule', 'europa', &
        'export', 'fabrik', 'fach', 'fachmann', 'faden', 'fahigkeit', 'fahne', 'fahrer', 'fahrrad', 'fahrt', 'fahrzeug', 'fall', &
        'falte', 'familie', 'fang', 'farbe', 'fass', 'fassade', 'fassung', 'feder', 'fehler', 'feier', 'feiertag', 'feind', &
        'feld', 'fell', 'fels', 'fenster', 'ferien', 'fern', 'fernsehen', 'fernseher', 'fertigung', 'fest', 'festplatte', &
        'festung', 'fett', 'feuer', 'feuerwehr', 'fieber', 'figur', 'filiale', 'film', 'filter', 'finanz', 'finger', 'firma', &
        'fisch', 'fischer', 'flache', 'flamme', 'flasche', 'fleisch', 'fliege', 'flug', 'flugel', 'flughafen', 'flugzeug', &
        'fluss', 'flussigkeit', 'flut', 'folge', 'folie', 'forderung', 'form', 'formel', 'forscher', 'forschung', 'forst', &
        'fortschritt', 'foto', 'fracht', 'frage', 'franken', 'frau', 'freiheit', 'freizeit', 'freund', 'freundschaft', &
        'frieden', 'friedhof', 'frist', 'frosch', 'frost', 'frucht', 'fruhling', 'fruhstuck', 'fuhrer', 'fuhrung', 'fund', &
        'funk', 'funktion', 'furst', 'fuss', 'fussball', 'futter', 'gabel', 'gang', 'gans', 'garage', 'garten', 'gas', 'gast', &
        'gasthaus', 'gebaude', 'geber', 'gebiet', 'gebirge', 'gebrauch', 'gebuhr', 'geburt', 'geburtstag', 'gedachtnis', &
        'gedanke', 'gedicht', 'gefahr', 'gefangnis', 'gefass', 'geflugel', 'gefuhl', 'gegend', 'gegenstand', 'gegenwart', &
        'gegner', 'gehalt', 'geheimnis', 'gehirn', 'geist', 'gelande', 'geld', 'gelenk', 'gemalde', 'gemeinde', 'gemeinschaft', &
        'gemuse', 'genehmigung', 'general', 'generation', 'genossenschaft', 'gepack', 'gerat', 'gerausch', 'gerechtigkeit', &
        'gericht', 'geruch', 'gerust', 'gesamt', 'gesang', 'geschaft', 'geschenk', 'geschichte', 'geschmack', 'geschoss', &
        'geschwindigkeit', 'gesellschaft', 'gesetz', 'gesicht', 'gesprach', 'gestalt', 'gestaltung', 'gestein', 'gesundheit', &
        'getranke', 'getreide', 'getriebe', 'gewalt', 'gewasser', 'gewebe', 'gewehr', 'gewerbe', 'gewerkschaft', 'gewicht', &
        'gewinn', 'gewitter', 'gewurz', 'gift', 'gipfel', 'gitarre', 'gitter', 'glas', 'glaube', 'gleichung', 'gleis', 'glied', &
        'glocke', 'gluck', 'gold', 'gott', 'grab', 'grad', 'gras', 'grenze', 'griff', 'grippe', 'gross', 'grosse', 'grund', &
        'grundlage', 'grundstuck', 'gruppe', 'gummi', 'gurke', 'gurt', 'guss', 'guter', 'haar', 'hafen', 'hagel', 'hahn', &
        'haken', 'halle', 'hals', 'halt', 'haltestelle', 'haltung', 'hammer', 'hand', 'handel', 'handler', 'handlung', &
        'handschuh', 'handwerk', 'handwerker', 'hang', 'hase', 'haupt', 'hauptstadt', 'haus', 'haushalt', 'haut', 'hebel', &
        'heft', 'heil', 'heim', 'heimat', 'heizung', 'held', 'helfer', 'helm', 'hemd', 'herbst', 'herd', 'herr', 'hersteller', &
        'herstellung', 'herz', 'heu', 'hilfe', 'himmel', 'hirsch', 'hirte', 'hitze', 'hobby', 'hochschule', 'hochzeit', 'hof', &
        'hohe', 'hohle', 'holz', 'honig', 'horn', 'hose', 'hotel', 'hufte', 'hugel', 'huhn', 'hulle', 'hund', 'hunger', &
        'husten', 'hut', 'hutte', 'idee', 'immobilie', 'impfung', 'import', 'index', 'industrie', 'information', 'ingenieur', &
        'inhalt', 'innen', 'insekt', 'insel', 'institut', 'instrument', 'integral', 'interesse', 'internet', 'investition', &
        'isolierung', 'jacke', 'jagd', 'jager', 'jahr', 'jahrhundert', 'jugend', 'junge', 'jurist', 'justiz', 'kabel', 'kabine', &
        'kaffee', 'kafig', 'kaiser', 'kakao', 'kalender', 'kalk', 'kalt', 'kalte', 'kamera', 'kamin', 'kamm', 'kammer', 'kampf', &
        'kanal', 'kandidat', 'kanne', 'kanone', 'kante', 'kapital', 'kapitan', 'kapitel', 'kappe', 'karte', 'kartoffel', &
        'karton', 'kase', &
        'kasse', 'kasten', 'katalog', 'katastrophe', 'kategorie', 'kater', 'katze', 'kauf', 'kaufer', 'kaufmann', 'kegel', &
        'keks', 'keller', 'kellner', 'kenntnis', 'kennzeichen', 'kern', 'kernkraft']
    character(len=WORD_LENGTH), parameter :: PART_2(*) = [character(len=WORD_LENGTH) :: 'kerze', 'kessel', 'kette', 'kilo', &
        'kind', 'kinder', 'kino', 'kirche', 'kirsche', 'kiste', 'klage', 'klang', 'klappe', 'klasse', 'klavier', 'kleid', &
        'kleider', 'kleidung', 'klima', 'klinge', 'klinik', 'kloster', 'knabe', 'knie', 'knochen', 'knopf', 'knoten', 'koch', &
        'koffer', 'kohl', 'kohle', 'kolben', 'kollege', 'komitee', 'kommission', 'kommunikation', 'komodie', 'konferenz', &
        'konflikt', 'kongress', 'konig', 'konigin', 'konto', 'kontrolle', 'konzept', 'konzern', 'konzert', 'kopf', 'kopie', &
        'korb', 'korn', 'korper', 'kosmetik', 'kosten', 'kraft', 'kraftwerk', 'kragen', 'kran', 'kranken', 'krankenhaus', &
        'krankheit', 'kraut', 'krebs', 'kredit', 'kreis', 'kreuz', 'kreuzung', 'krieg', 'krieger', 'krimi', 'krippe', 'krise', &
        'kritik', 'krone', 'kruste', 'kuche', 'kuchen', 'kugel', 'kuh', 'kuhl', 'kuhlschrank', 'kuhlung', 'kultur', 'kunde', &
        'kunst', 'kunstler', 'kunststoff', 'kupfer', 'kuppel', 'kurs', 'kurve', 'kurz', 'kuste', 'labor', 'lack', 'laden', &
        'ladung', 'lage', 'lager', 'lampe', 'land', 'lander', 'landschaft', 'landwirtschaft', 'larm', 'lauf', 'laufer', &
        'laufwerk', 'laune', 'lautsprecher', 'lawine', 'leben', 'lebensmittel', 'leber', 'leder', 'leergut', 'lehre', 'lehrer', &
        'lehrgang', 'leib', 'leiche', 'leichtigkeit', 'leim', 'leine', 'leinwand', 'leistung', 'leiter', 'leitung', 'lektion', &
        'leser', 'licht', 'liebe', 'lied', 'lieferant', 'lieferung', 'liege', 'linie', 'linse', 'lippe', 'liste', 'liter', &
        'literatur', 'lizenz', 'loch', 'locke', 'loffel', 'logik', 'lohn', 'lokal', 'lokomotive', 'losung', 'lowe', 'luft', &
        'luge', 'lunge', 'lust', 'macht', 'madchen', 'magen', 'magnet', 'mahlzeit', 'mais', 'makler', 'maler', 'malerei', &
        'management', 'mangel', 'mann', 'manner', 'mannschaft', 'mantel', 'marke', 'markt', 'marmor', 'marsch', 'maschine', &
        'maske', 'mass', 'masse', 'material', 'mathematik', 'matratze', 'matte', 'mauer', 'maus', 'medaille', 'medien', &
        'medikament', 'medizin', 'meer', 'mehl', 'mehrheit', 'meile', 'meinung', 'meister', 'meldung', 'melodie', 'menge', &
        'mensch', 'menschen', 'merkmal', 'messe', 'messer', 'messung', 'metall', 'meteorologie', 'methode', 'metzger', 'miete', &
        'mieter', 'mikrofon', 'milch', 'milliarde', 'million', 'minderheit', 'mineral', 'minister', 'ministerium', 'minute', &
        'mischung', 'missbrauch', 'mitarbeiter', 'mitglied', 'mittag', 'mitte', 'mitteilung', 'mittel', 'mobel', 'mobil', &
        'mode', 'modell', 'moderator', 'monat', 'mond', 'montage', 'moor', 'moos', 'moral', 'mord', 'morder', 'morgen', 'motor', &
        'motorrad', 'mowe', 'mucke', 'muhle', 'mull', 'mund', 'munze', 'museum', 'musik', 'musiker', 'muskel', 'muster', &
        'mutter', 'mutze', 'nachbar', 'nachfolge', 'nachfrage', 'nachmittag', 'nachricht', 'nacht', 'nachweis', 'nadel', &
        'nagel', 'nahrung', 'nahrungsmittel', 'name', 'nase', 'natur', 'nebel', 'neffe', 'nest', 'netz', 'netzwerk', &
        'niederlage', 'niederlassung', 'niederschlag', 'niere', 'norden', 'norm', 'not', 'note', 'notiz', 'nudel', 'nummer', &
        'nuss', 'nutzer', 'nutzung', 'oberflache', 'oberst', 'objekt', 'obst', 'ofen', 'offizier', 'ohr', 'onkel', 'oper', &
        'operation', 'opfer', 'optik', 'orange', 'orchester', 'ordner', 'ordnung', 'organ', 'organisation', 'orgel', &
        'orientierung', 'original', 'ort', 'ost', 'osten', 'oster', 'ozean', 'paar', 'packung', 'paket', 'palast', 'panne', &
        'panzer', 'papagei', 'papier', 'pappel', 'paradies', 'park', 'parkplatz', 'parlament', 'partei', 'partner', 'pass', &
        'passwort', 'pate', 'patent', 'patient', 'pause', 'pech', 'pelz', 'pension', 'person', 'personal', 'perspektive', &
        'pfad', 'pfand', 'pfanne', 'pfarrer', 'pfeffer', 'pfeife', 'pfeil', 'pferd', 'pferde', 'pflanze', 'pflanzen', &
        'pflaster', 'pflege', 'pflicht', 'philosophie', 'physik', 'pilot', 'pilz', 'pinsel', 'pirat', 'plan', 'planet', &
        'planung', 'platte', 'platz', 'politik', 'politiker', 'polizei', 'polizist', 'portal', 'portion', 'position', 'post', &
        'posten', 'praxis', 'predigt', 'preis', 'premiere', 'presse', 'priester', 'prinz', 'prinzip', 'privat', 'probe', &
        'problem', 'produkt', 'produktion', 'professor', 'profil', 'programm', 'programmierung', 'projekt', 'prozent', &
        'prozess', 'prufung', 'publikum', 'puls', 'pulver', 'pumpe', 'punkt', 'puppe', 'putz', 'pyramide', 'quadrat', &
        'qualitat', 'quelle', 'quittung', 'quote', 'rabatt', 'rad', 'radio', 'rahmen', 'rakete', 'rand', 'rasen', 'rat', &
        'rathaus', 'ratte', 'raub', 'rauber', 'rauch', 'raum', 'reaktion', 'reaktor', 'rechner', 'rechnung', 'recht', 'rede', &
        'redner', 'reform', 'regal', 'regel', 'regen', 'regierung', 'region', 'register', 'reich', 'reifen', 'reihe', &
        'reihenfolge', 'reinigung', 'reis', 'reise', 'rente', 'reparatur', 'republik', 'reserve', 'rest', 'restaurant', &
        'rettung', 'revolution', 'rezept', 'richter', 'richtlinie', 'richtung', 'riese', 'rind', 'rinder', 'ring', 'rinne', &
        'risiko', 'riss', 'ritter', 'rock', 'roggen', 'rohr', 'rohstoff', 'rolle', 'roman', 'rose', 'rost', 'route', 'rucken', &
        'ruckgang', 'ruder', 'ruf', 'ruhe', 'rumpf', 'runde', 'rundfunk', 'saal', 'saat', 'sache', 'sack', 'saft', 'sahne', &
        'saison', 'salat', 'salbe', 'salz', 'sammler', 'sammlung', 'sand', 'sanger', 'sarg', 'satellit', 'satz', 'sauce', &
        'sauerstoff', 'saule', 'schach', 'schacht', 'schaden', 'schaf', 'schafer', 'schale', 'schall', 'schalter', 'schaltung', &
        'scham', 'schatten', 'schatz', 'schau', 'schaufel', 'schaum', 'schein', 'schenkel', 'schere', 'scherz', 'scheune', &
        'schicht', 'schicksal', 'schiene', 'schiff', 'schild', 'schimmel', 'schinken', 'schirm', 'schlacht', 'schlaf', 'schlag', &
        'schlager', 'schlamm', 'schlange', 'schlauch', 'schleife', 'schleuse', 'schlitten', 'schloss', 'schlucht', 'schluck', &
        'schluss', 'schlussel', 'schmerz', 'schmetterling', 'schmied', 'schmiede', 'schmuck', 'schmutz', 'schnabel', 'schnaps', &
        'schnecke', 'schnee', 'schneider', 'schnell', 'schnitt', 'schnittstelle', 'schnur', 'schokolade', 'schonheit', &
        'schrank', 'schraube', 'schrei', 'schreiben', 'schreiber', 'schrift', 'schriftsteller', 'schritt', 'schrott', &
        'schublade', 'schuh', 'schuld', 'schule', 'schuler', 'schulter', 'schuppe', 'schuss', 'schussel', 'schutt', 'schutz', &
        'schwager', 'schwanz', 'schwarm', 'schwefel', 'schwein', 'schweine', 'schweiss', 'schwelle', 'schwert', 'schwester', &
        'schwimmbad', 'schwindel', 'schwingung', 'see', 'seele', 'segel', 'sehnsucht', 'seide', 'seife', 'seil', 'seite', &
        'sekretar', 'sekunde', 'selbst', 'semester', 'sender', 'sendung', 'senf', 'sensor', 'serie', 'server', 'service', &
        'sessel', 'sicherheit', 'sicherung', 'sicht', 'sieb', 'siedlung', 'sieg', 'sieger', 'signal', 'silber', 'sinn', 'sirup', &
        'sitte', 'sitz', 'sitzung', 'skizze', 'sklave', 'socke', 'soda', 'sofa', 'software', 'sohn', 'soldat', 'sommer', &
        'sonde', 'sonder', 'sonne', 'sorge', 'sorte', 'soziologie', 'spalt', 'spalte', 'spannung', 'sparkasse', 'spass', &
        'speck', 'speicher', 'speise', 'spektrum', 'sperre', 'spezial', 'spiegel', 'spiel', 'spieler', 'spielzeug', 'spinat', &
        'spinne', 'spion', 'spirale', 'spitze', 'splitter', 'sport', 'sportler', 'sprache', 'sprecher', 'sprengstoff', &
        'springer', 'spritze', 'sprudel', 'sprung', 'spule', 'spur', 'staat', 'stab', 'stabilitat', 'stadion', 'stadt', &
        'stadte', 'staffel', 'stahl', 'stall', 'stamm', 'stand', 'standard', 'standort', 'stark', 'starke', 'start', 'station', &
        'statistik', 'statue', 'stau', 'staub', 'stecker', 'stein', 'steinbruch']
    character(len=WORD_LENGTH), parameter :: PART_3(*) = [character(len=WORD_LENGTH) :: 'stelle', 'stellung', 'stempel', &
        'stern', 'steuer', 'steuerung', 'stich', 'stiefel', 'stiel', 'stier', 'stift', 'stiftung', 'stil', 'stille', 'stimme', &
        'stimmung', 'stirn', 'stoff', 'stollen', 'storch', 'storung', 'stoss', 'strafe', 'strahl', 'strahlung', 'strand', &
        'strasse', 'strategie', 'strauch', 'strauss', 'strecke', 'streich', 'streifen', 'streik', 'streit', 'stress', 'strich', &
        'strick', 'stroh', 'strom', 'stromung', 'struktur', 'strumpf', 'stube', 'stuck', 'student', 'studie', 'studium', &
        'stufe', 'stuhl', 'stunde', 'sturm', 'sturz', 'stutze', 'subvention', 'suche', 'sucht', 'suden', 'sumpf', 'sunde', &
        'suppe', 'symbol', 'symptom', 'system', 'szene', 'tabak', 'tabelle', 'tablette', 'tafel', 'tag', 'tagung', 'taktik', &
        'tal', 'talent', 'tank', 'tanne', 'tante', 'tanz', 'tanzer', 'tapete', 'tasche', 'tasse', 'tastatur', 'taste', &
        'tatigkeit', 'tatsache', 'taube', 'tausch', 'taxi', 'technik', 'technologie', 'tee', 'teich', 'teig', 'teil', &
        'teilchen', 'teilnahme', 'teilnehmer', 'telefon', 'teller', 'tempel', 'temperatur', 'tempo', 'tendenz', 'tennis', &
        'teppich', 'termin', 'terrasse', 'test', 'teufel', 'text', 'theater', 'thema', 'theologie', 'theorie', 'therapie', &
        'thermometer', 'thron', 'tiefe', 'tier', 'tinte', 'tipp', 'tisch', 'titel', 'tochter', 'tod', 'toilette', 'tomate', &
        'ton', 'topf', 'tor', 'torte', 'tourismus', 'tourist', 'tracht', 'tradition', 'trager', 'trainer', 'training', &
        'transport', 'traube', 'trauer', 'traum', 'treffen', 'treiber', 'trend', 'trennung', 'treppe', 'trick', 'trieb', &
        'trinkwasser', 'tritt', 'trocken', 'trommel', 'tropfen', 'trost', 'tuch', 'tugend', 'tumor', 'tunnel', 'tur', 'turm', &
        'turnier', 'tute', 'typ', 'ubergang', 'uberschrift', 'ubersetzer', 'ubersetzung', 'ubersicht', 'uberwachung', 'ubung', &
        'ufer', 'uhr', 'umfang', 'umfrage', 'umgebung', 'umsatz', 'umwelt', 'unfall', 'ungluck', 'uniform', 'universitat', &
        'unkraut', 'unterhalt', 'unterhaltung', 'unterkunft', 'unterlage', 'unternehmen', 'unternehmer', 'unterricht', &
        'unterschied', 'unterschrift', 'unterstutzung', 'untersuchung', 'urkunde', 'urlaub', 'ursache', 'ursprung', 'urteil', &
        'vakuum', 'vase', 'vater', 'ventil', 'verband', 'verbindung', 'verbot', 'verbrauch', 'verbraucher', 'verbrechen', &
        'verbrecher', 'verein', 'vereinigung', 'verfahren', 'verfassung', 'vergangenheit', 'vergleich', 'vergnugen', &
        'verhalten', 'verhaltnis', 'verhandlung', 'verkauf', 'verkaufer', 'verkehr', 'verlag', 'verlauf', 'verletzung', &
        'verlust', 'vermittlung', 'vermogen', 'verordnung', 'verpackung', 'verrat', 'versammlung', 'versand', 'versicherung', &
        'version', 'versorgung', 'versprechen', 'verstand', 'versuch', 'verteidigung', 'verteilung', 'vertrag', 'vertrauen', &
        'vertreter', 'vertretung', 'vertrieb', 'verwaltung', 'verwandtschaft', 'verwendung', 'verzeichnis', 'vieh', 'vogel', &
        'volk', 'volker', 'volks', 'volumen', 'vorbild', 'vorhang', 'vorrat', 'vorsitz', 'vorsorge', 'vorstand', 'vorstellung', &
        'vorteil', 'vortrag', 'vulkan', 'waage', 'wache', 'wachs', 'wachstum', 'wachter', 'waffe', 'wagen', 'wahl', 'wahler', &
        'wahrheit', 'wahrung', 'wald', 'walze', 'wand', 'wandel', 'wanderung', 'wange', 'wanne', 'ware', 'waren', 'warme', &
        'warnung', 'wartung', 'wasche', 'waschmaschine', 'wasser', 'wasserstoff', 'watte', 'wechsel', 'weg', 'weide', &
        'weihnacht', 'weihnachten', 'weihnachts', 'wein', 'weisheit', 'weizen', 'welle', 'welt', 'weltkrieg', 'werbung', 'werk', &
        'werkstatt', 'werkzeug', 'wert', 'wespe', 'weste', 'westen', 'wettbewerb', 'wetter', 'wettkampf', 'wiese', 'wild', &
        'wille', 'wind', 'winkel', 'winter', 'wirbel', 'wirkung', 'wirt', 'wirtschaft', 'wissen', 'wissenschaft', &
        'wissenschaftler', 'witz', 'woche', 'wochen', 'wohl', 'wohnung', 'wolf', 'wolke', 'wolle', 'wort', 'worter', &
        'worterbuch', 'wunde', 'wunder', 'wunsch', 'wurf', 'wurfel', 'wurm', 'wurst', 'wurzel', 'wuste', 'zahl', 'zahler', &
        'zahlung', 'zahn', 'zange', 'zauber', 'zaun', 'zehe', 'zeichen', 'zeichner', 'zeichnung', 'zeile', 'zeit', 'zeitpunkt', &
        'zeitraum', 'zeitschrift', 'zeitung', 'zelle', 'zelt', 'zement', 'zentrum', 'zeuge', 'zeugnis', 'ziege', 'ziegel', &
        'ziel', 'zimmer', 'zink', 'zinn', 'zins', 'zirkus', 'zitat', 'zitrone', 'zoll', 'zone', 'zopf', 'zucht', 'zucker', &
        'zufall', 'zug', 'zugang', 'zukunft', 'zulassung', 'zunge', 'zusammenarbeit', 'zusammenhang', 'zustand', 'zutat', &
        'zweck', 'zweifel', 'zweig', 'zwiebel', 'zwilling', 'zylinder']
    character(len=WORD_LENGTH), parameter, public :: GERMAN_WORDS(*) = [PART_1, PART_2, PART_3]

end module fortsearch_german_words
