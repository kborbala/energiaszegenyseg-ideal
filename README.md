# Energiaszegénység skót háztartásokban – az IDEAL-adatbázis elemzése

Ez a tárhely az ELTE TáTK MSc szakdolgozatom (2026) elemzéseinek R-kódját tartalmazza. A dolgozat 255 skóciai háztartás szenzorokkal mért energiafogyasztásán, beltéri hőmérsékletén és kérdőíves adatain vizsgálja az energiaszegénységet két módszerrel:

- **klaszterelemzés** (hierarchikus, Ward-módszer) a háztartások fogyasztási és hőmérsékleti mintázatai, valamint kérdőíves indexek alapján,
- **generalizált additív vegyes modellek (GAMM)** az órás beltéri hőmérséklet és a kültéri hőmérséklet kapcsolatára, háztartásonkénti véletlen meredekséggel és napi görbékkel, AR(1)-szerkezetű hibataggal, valamint egy napi gázfogyasztási modell.

Szerző: Kécza Rebeka Borbála

## Adatok

Az adatok nem részei a tárhelynek. A letöltésük módja és a szükséges mappaszerkezet az [adatok/README.md](adatok/README.md) fájlban található.

## Felépítés

```
R/
  00_beallitasok.R                 elérési utak, csomagok – mindig ezzel kezdj
  01_elokeszites_munkanaplo/       az adatelőkészítés és a korai elemzések teljes munkanaplója (1–709. lépés)
  02_klaszter_es_kiegeszito/       metaadatok, klaszterek jellemzése, szelekció, indexellenőrzés, költségteher
  03_gamm/                         a GAMM újraillesztése és a végleges modell, ellenőrzések
  04_abrak_es_ellenorzes/          a dolgozat ábrái és a közölt számok kiíratása
archiv/                            korábbi, a végleges változattal felváltott szkriptek
adatok/                            ide kerülnek a letöltött adatok (nincsenek feltöltve)
```

A fájlnevekben szereplő számok az elemzési lépések sorszámai, ezekre a szkriptek fejlécei és a dolgozat is hivatkoznak.

## Futtatás

Minden szkript R-ben, `encoding = "UTF-8"` beállítással futtatandó. A lépések a munkamappába mentett `.rds` fájlokon keresztül épülnek egymásra.

1. `R/00_beallitasok.R` – itt kell megadni az adatok és a munkamappa helyét.
2. `R/01_elokeszites_munkanaplo/` – a hat rész sorrendben, ugyanabban az R-munkamenetben. Ez állítja elő a későbbi lépések bemeneti fájljait, például a klaszterezési adatokat (568., 570.), az indexeket (608., 647.), a GAMM adatállományait (656., 671., 679.) és a napi gázmodellt (674–696.).
3. `R/02_klaszter_es_kiegeszito/metaadatok_haztartasszint_700.R`, majd `kiegeszito_elemzesek_701_703.R`.
4. `R/03_gamm/gamm_ujraillesztes_710_715.R`, majd `gamm_vegleges_716.R` – a konzulensi javaslatok szerinti modell (véletlen meredekség, háztartásonkénti napi görbe, ρ-rács, 24 órás gördülő kültéri átlag).
5. `R/02_klaszter_es_kiegeszito/konzulensi_ellenorzesek_720_721.R` (additív indexek, szelekció), `klaszter_szelekcio_701_702_722.R`, `klaszter_futes_723_724.R`.
6. `R/03_gamm/gamm_regi_uj_excel_740.R` (a régi és az új modell összevetése).
7. `R/02_klaszter_es_kiegeszito/koltsegteher_741.R`, majd `epulet_jovedelem_742.R`.
8. `R/03_gamm/visszajelzes_ellenorzes_743.R`, `konzulensi_keresek_746.R` (k = 10-es kültéri simító, autokorreláció, a gördülő ablak ellenőrzése), `concurvity_teljes_747.R`.
9. `R/03_gamm/gamm_k10_vegleges_760b.R` – a végleges, k = 10-es modell minden közölt eredménye.
10. `R/04_abrak_es_ellenorzes/abrak_vegleges_770.R` (ábrák), `ellenorzes_780.R` (a korábbi ellenőrzések számai).

A GAMM-illesztések nagy memóriát igényelnek (kb. 400 ezer órás megfigyelés). A teljes szerkezetű concurvity-vizsgálat a memória miatt az órák véletlenszerűen kiválasztott 25%-án fut.

## Megjegyzések

- A `01_elokeszites_munkanaplo` mappa az eredeti, egyetlen fájlban vezetett munkanapló hat részre bontva. Feltáró lépéseket és elvetett próbálkozásokat is tartalmaz, a lépésszámozás néhol újraindul. Nem tisztított folyamat, hanem az elemzés teljes, visszakövethető története.
- A szkriptekben a szorzást a `szor()` segédfüggvény végzi (`szor(a, b)` = a és b szorzata).
- Felhasznált fő csomagok: dplyr, tidyr, readr, mgcv, cluster, MASS, sandwich, lmtest, fixest.
