// Charts of this site: the Charta renderer (lib/charta, a git submodule; docs in lib/charta/README.md)
// with the site's branding. Data in chart_data/, map boundaries in geo/, both in the site root.
import { configure, renderAll } from "../lib/charta/js/charts.js";

configure({
  root: new URL("..", import.meta.url), // site root, wherever the page lives
  logo: new URL("img/cesko-v-cislech-znacka-svetla.svg", import.meta.url),
  // the page the chart is on, e.g. ceskovcislech.org/hdp_rust (data-address is set in _layouts/default.html)
  address: document.documentElement.dataset.address || "ceskovcislech.org",
  // Groups at the top of every selection menu (a chart shows those that have at least one of its values; a group
  // replaces the selection, so each includes Česko). Names as in R/zeme.csv.
  selectGroups: {
    "Sousedé": ["Česko", "Německo", "Rakousko", "Polsko", "Slovensko", "Maďarsko"],
    // former Eastern bloc, Yugoslavia, Albania and the Soviet Union, Central Asia included
    "Postkomunistické země": [
      "Česko", "Slovensko", "Polsko", "Maďarsko", "Slovinsko", "Chorvatsko", "Rumunsko", "Bulharsko", "Estonsko",
      "Lotyšsko", "Litva", "Albánie", "Bosna a Hercegovina", "Srbsko", "Černá Hora", "Kosovo", "Severní Makedonie",
      "Srbsko, Černá Hora a Kosovo", "Ukrajina", "Bělorusko", "Moldavsko", "Rusko", "Gruzie", "Arménie",
      "Ázerbájdžán", "Kazachstán", "Uzbekistán", "Turkmenistán", "Kyrgyzstán", "Tádžikistán",
    ],
    "Státy EU": [
      "Belgie", "Bulharsko", "Chorvatsko", "Dánsko", "Estonsko", "Finsko", "Francie", "Irsko", "Itálie", "Kypr",
      "Litva", "Lotyšsko", "Lucembursko", "Malta", "Maďarsko", "Nizozemsko", "Německo", "Polsko", "Portugalsko",
      "Rakousko", "Rumunsko", "Slovensko", "Slovinsko", "Česko", "Řecko", "Španělsko", "Švédsko", "EU",
    ],
    // World Bank high-income countries as of 2026-12-21 (the classification changes every 1 July):
    // api.worldbank.org/v2/country?incomeLevel=HIC
    "Bohaté země": [
      "Americká Samoa", "Americké Panenské ostrovy", "Andorra", "Antigua a Barbuda", "Aruba", "Austrálie", "Bahamy",
      "Bahrajn", "Barbados", "Belgie", "Bermudy", "Britské Panenské ostrovy", "Brunej", "Bulharsko", "Chile",
      "Chorvatsko", "Curaçao", "Dánsko", "Estonsko", "Faerské ostrovy", "Finsko", "Francie", "Francouzská Polynésie",
      "Gibraltar", "Grónsko", "Guam", "Guernsey", "Guyana", "Hongkong", "Irsko", "Island", "Itálie", "Izrael",
      "Japonsko", "Jersey", "Jižní Korea", "Kajmanské ostrovy", "Kanada", "Katar", "Kostarika", "Kuvajt", "Kypr",
      "Lichtenštejnsko", "Litva", "Lotyšsko", "Lucembursko", "Macao", "Malta", "Maďarsko", "Monako", "Nauru",
      "Nizozemsko", "Norsko", "Nová Kaledonie", "Nový Zéland", "Německo", "Omán", "Ostrov Man", "Palau", "Panama",
      "Polsko", "Portoriko", "Portugalsko", "Rakousko", "Rumunsko", "Rusko", "San Marino", "Saúdská Arábie",
      "Severní Mariany", "Seychely", "Singapur", "Slovensko", "Slovinsko", "Spojené arabské emiráty",
      "Spojené království", "Svatý Kryštof a Nevis", "Svatý Martin (francouzská část)",
      "Svatý Martin (nizozemská část)", "Trinidad a Tobago", "Turks a Caicos", "USA", "Uruguay", "Česko", "Řecko",
      "Španělsko", "Švédsko", "Švýcarsko",
    ],
  },
});
renderAll();
