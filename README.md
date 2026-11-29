## Stortingets verv og økonomiske interesser

Stortinget publiserer jevnlig en oversikt over politikernes verv og økonomiske interesser. Disse legges ut som en pdf-fil på Stortingets nettsider: https://www.stortinget.no/no/stortinget-og-demokratiet/representantene/okonomiske-interesser/

En pdf slik stor pdf er imidlertid noe vanskelig å holde orden på, og versjonshistorikk er derfor gunstig.
Filene, med git-historikk, ligger i data-mappen: https://github.com/andjar/Stortingets-interesseregister/tree/main/data/processed Merk at tidspunkt for commit er satt til da pdf-rapporten ble lagt ut.

En nettside med oversikt per politiker og per dato er generert ut fra dette datamaterialet og ligger her: https://andjar.github.io/Stortingets-interesseregister/

Merk at dette prosjektet ikke har noen tilknytning til Stortinget eller one politisk parti og at feil kan forekomme. Ved tvil, sjekk alltid grunnmaterialet

### Wikidata

Mappen [`wikidata/`](wikidata/README.md) inneholder verktøy som henter ut strukturerte opplysninger fra registeret (verv, arbeidsgivere, aksjer), kobler dem til Wikidata og sammenligner de to i begge retninger. Resultatet vises på nettsiden når det er tilgjengelig.
