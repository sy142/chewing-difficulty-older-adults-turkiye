# Birim maliyet ve senaryo parametreleri: kaynak raporu

Hazırlanma: 24 Kasım 2026. Parametre tablosu: `birim_maliyetler.csv` (72 satır, A01a–F05). Bu rapor yalnız girdileri belgeler. Toplam hesap yapılmadı.

Kural: Tabloya yalnız açılıp okunan ve sayının kaynakta görüldüğü değerler girdi. Türetilmiş değerlerin (ör. puan × katsayı, aylık/225) formülü `not` sütunundadır. Bulunamayan alanlar "doğrulanamadı" olarak bırakıldı.

---

## A. Diş hizmetleri: SGK/SUT fiyatları ve kapsam kuralları

### Hangi ek, hangi tebliğ?

- Diş fiyatlarının yer aldığı ek **EK-2/Ç "Diş Tedavileri Puan Listesi"**dir. EK-2B değildir; EK-2B hizmet başı genel işlem listesidir.
- Güncel liste, **10.12.2025 tarihli ve 33103 sayılı Resmî Gazete**'de yayımlanan SGK SUT Değişiklik Tebliği'nin md. 4(ç) Ek-4'üdür. Liste **1.1.2026'da** yürürlüğe girdi (md. 5(c)). Dayanağı Sağlık Hizmetleri Fiyatlandırma Komisyonu'nun **2025/10** sayılı kararıdır (aynı RG). Kararda listenin "işlem puanlarının artırılarak" yeniden belirlendiği yazar.
- 2026 içindeki SUT değişiklikleri tek tek kontrol edildi. Tarihler: 17.01, 08.04, 23.05, 29.06, 01.07, 29.08 ve 02.10.2026.
  - EK-2/Ç'ye yalnız 17.01.2026 değişikliği dokundu ve yalnız 403020, 405012 ile yeni 405013 kodlarını değiştirdi.
  - Hedef kodlar değişmedi.
  - 03.10–24.11.2026 arasındaki RG fihristleri tarandı; yeni SUT değişikliği yok.
- Puan TL'ye **0,593** katsayısıyla çevrilir (SUT 2.2 fıkra 15). Sonuç yuvarlama yapılmadan virgülden sonra iki hane alınır.

### 2026 fiyatları (RG 10.12.2025, Ek-4; taranmış PDF s. 210–212'den okundu)

| Kod | İşlem | Puan | TL (puan × 0,593) |
|---|---|---|---|
| 401010 | Diş hekimi muayenesi | 194,11 | 115,10 |
| 401080 | Ortopantomograf (panoramik) film | 359,57 | 213,22 |
| 404010 | Akrilik tam protez, tek çene | 4.315,61 | 2.559,15 |
| 404020 | Akrilik bölümlü protez, tek çene | 4.315,61 | 2.559,15 |
| 404030/404040 | Metal kaideli tam/bölümlü protez, tek çene | 5.567,22 | 3.301,36 |
| 404060 | Rebazaj (kaide yenileme), tek çene | 748,04 | 443,58 |
| 404080 | Besleme, tek çene | 517,82 | 307,06 |
| 405010 | Diş çekimi, infiltrasyon anestezisi ile | 489,02 | 289,98 |

Notlar:
- Protez bedeline malzeme, döküm ve işçilik dahildir (SUT 2.4.1.A(1)).
- Üniversite diş hekimliği fakülteleri, radyografiler hariç puana **%50** ekleyerek faturalar.
- Diş işlemleri hizmet başı faturalanır (SUT 2.2.1.B-2(2)(e)).

### 2025 fiyatları: doğrulanamadı

2025'te geçerli tam EK-2/Ç listesi açık kaynakta bulunamadı. Denenen yollar:
- TDB'nin PDF kopyası: site otomatik isteği reddediyor; Wayback'te yalnız 2026 kopyası var.
- SGK sitesi.
- Lexpera: tam metin abonelik gerektiriyor.

Doğrulanan tek ipucu **A11** satırındadır. SHFK 2024/9 kararında (RG 12.12.2024) puanı belirlenen beş kodun 2026 puanları tam olarak **1,2000 katıdır**:

| Kod | 2025 puanı | 2026 puanı |
|---|---|---|
| 402150 | 959,04 | 1.150,85 |
| 402152 | 1.366,62 | 1.639,94 |
| 402153 | 2.013,99 | 2.416,79 |
| 402251 | 73,01 | 87,61 |
| 405012 | 210,05 | 252,06 |

Bu oran, hedef kodlar için 2025 değeri yerine konmadı. Gerekirse yalnız duyarlılık analizinde ve açıkça belirtilerek kullanılmalı.

### SGK kapsam kuralları (mevzuat.gov.tr birleşik SUT metni; 02.10.2026'ya kadar işlenmiş)

- **Protez katılım payı** (SUT 1.8.3):
  - Kurumdan gelir ve aylık alanlar ile bakmakla yükümlü oldukları için **%10**.
  - Diğer kişiler için **%20**.
  - Üst sınır: protezin alındığı tarihteki brüt asgari ücretin **%75'i**; her protez ayrı değerlendirilir.
  - 65+ nüfusun büyük kısmı emekli olduğundan fiilî oran büyük olasılıkla %10'dur.
  - Kapsamdaki kodlar: 404.010, 404.020, 404.030, 404.040, 404.050 ve diğer sabit/hareketli protez kodları.
- **Yenileme süresi 4 yıldır**, 5 yıl değil (SUT 2.4.1(3)). Trafik ve iş kazası ile neoplaziye bağlı çene kaybında süre aranmaz.
- **65+ için özel kural bulunamadı.** Diş ve protez maddelerinde yaşa bağlı hüküm yoktur.
- **Yalnız sözleşmeli resmî sunucu kapsamdadır.** Özel muayenehane ve kliniklerdeki diş tedavisi SGK tarafından ödenmez (SUT 2.4.1.B-1(1)). İstisnalar ortodonti ve %40+ engellilerdir.
- **Muayene katılım payı** (SUT 1.8.1, 1.7.2026 değişikliği):
  - Birinci basamakta 0 TL.
  - ADSM dahil ikinci basamak resmî sunucuda 50 TL. ADSM'nin ikinci basamak olduğu SUT 1.4.2.A(3)'te yazar.
  - EAH ve fakültelerde 90 TL.
  - 1.1–30.6.2026 dönemi tutarı birincil metinden doğrulanmadı.
- **SGK net yükü:** Bütçe etkisinde SUT bedelinden kişiden alınan katılım payı düşülebilir. Bu bir yöntem tercihidir ve raporda belirtilmelidir.

---

## B. Ücret

| Kalem | 2025 | 2026 | Kaynak |
|---|---|---|---|
| Günlük brüt asgari ücret | 866,85 TL | 1.101,00 TL | AÜTK kararları, RG 27.12.2024/32765 ve 26.12.2025/33119 |
| Aylık brüt (× 30) | 26.005,50 TL | 33.030,00 TL | RG değeri × 30; alomaliye tablosuyla tutarlı |
| Saatlik brüt (/225) | 115,58 TL | 146,80 TL | hesap |
| SGK işveren payı | %20,75 | %21,75 | 5510 md. 81: MYÖ işveren payı %11'den %12'ye çıktı (7566 sayılı Kanun md. 23) |
| İşsizlik işveren payı | %2 | %2 | 4447 md. 49 |
| İşveren maliyeti, indirimsiz | 31.921,75 TL (141,87 TL/saat) | 40.874,63 TL (181,67 TL/saat) | hesap; alomaliye ile birebir |
| Hazine desteği, imalat dışı | 4 puan: 30.881,53 TL | 2 puan: 40.214,03 TL (178,73 TL/saat) | 5510 md. 81(ı); 7566 md. 23 |
| Hazine desteği, imalat | 5 puan: 30.621,47 TL | 5 puan: 39.223,13 TL | 5510 geçici md. 108 (31.12.2026'ya kadar) |

**225 saat kuralının dayanağı:**
- Kanunda "225" sayısı geçmez. Kural, 4857 sayılı İş Kanunu md. 63'teki haftalık en çok 45 saatlik süreden türetilmiş yargı içtihadıdır: 45/6 = 7,5 saat/gün; 7,5 × 30 gün = 225.
- Son örnek karar: Yargıtay 9. HD, E. 2025/7762, K. 2025/9251, T. 27.11.2025. Kararda "aylık ücretinin 225'e bölünmesi" ifadesi geçer.
- Alternatif bölen: TÜİK Kazanç Yapısı 2023'te aylık ücretli çalışılan saat **200**dür.

**Kişisel bakım çalışanlarının kazancı:**
- ISCO 53/5322 düzeyinde resmî veri **doğrulanamadı**.
  - TÜİK Kazanç Yapısı İstatistikleri yalnız 1 haneli meslek grubu yayımlıyor ve tablo dosyasına otomatik erişim engellendi.
  - Eurostat SES 2022 Türkiye'yi içermiyor.
- En yakın resmî vekil: **ILOSTAT, TÜİK HİA mikroverisi, ISCO-08 ana grup 5 (Hizmet ve satış elemanları), 2025.**
  - Aylık ortalama kazanç 29.187,41 TL; saatlik 161,92 TL.
  - Tüm meslekler: aylık 39.486,80 TL; saatlik 240,93 TL.
  - Grup 5 satış elemanlarını da içerdiğinden geniş bir vekildir. Brüt/net ayrımı ILOSTAT çıktısında belirtilmiyor.

---

## C. Gayriresmî bakım saati

### Türkiye

| Kaynak | Örneklem | Değer | Kullanım notu |
|---|---|---|---|
| Bölüktaş 2021, Turk J Geriatr 24(2):287-295 | 154 aile bakım vereni (toplumda yaşayan Alzheimer hastaları) | **4,8 saat/gün** (≈33,6 saat/hafta) | Demansa özgü; üst uç |
| Akış 2021 (nitel), aktaran İpek ve Güneş Gencer, Geriatrik Bilimler Dergisi derlemesi | 24 yaşlı bakım veren | **35–50 saat/hafta** | Birincil makale açılamadı; ikincil aktarım |
| Gok Metin ve ark. 2019, J Transcult Nurs 30(3):222-230 | 131 kırılgan yaşlı–bakım veren ikilisi, Ankara | Ortalama yok. ">8 saat/gün" bakım verenlerde yük daha yüksek | Yalnız kategori eşiği |
| TÜİK Zaman Kullanım Araştırması 2025 (bülten 62065, Tablo T4) | Ulusal, 15+ | "Yetişkin hanehalkı ferdine yardım" hanehalkı ve aile bakımı zamanının **%1,64**'ü | Kişi başı nüfus ortalaması; bakım veren başına saat değil |
| Eurostat EHIS wave 3 (TÜİK TSA 2019) | Ulusal | Haftada en az bir kez bakım veren: 65+'da **%4,3**, 15+'da %8,4 (AB-27 65+: %16,1) | Saat dağılımı yayımlanmıyor |

TÜİK Zaman Kullanım 2014-2015 bülteninde yetişkin bakımına ayrı süre verilmiyor.

### Avrupa (karşılaştırma)

- **Ecorys / Avrupa Komisyonu (2021),** EHIS 2013-15 ve EQLS 2016 verisi:
  - Bakım verenler ortalama **16 saat/hafta** bakım veriyor.
  - Dağılım: <10 saat %54; 10–20 saat %25; 20–40 saat %11; 40+ saat %10.
  - 75+ bakım verenlerde ≥20 saat payı %43.
- **OECD (2022),** EHIS 2014: istihdam dışındaki çalışma çağı bakım verenlerin dörtte birinden fazlası haftada ≥20 saat bakım veriyor; tam zamanlı çalışanlarda bu oran 1/6.
- SHARE Türkiye'yi kapsamadığı için Türkiye için SHARE değeri yok.

### TSA 2025 bantları (bilgi)

Bantlar: <5, 5–10, 10–20, 20–30, 30–40, ≥40 saat/hafta. Önerilen orta noktalar: 2,5; 7,5; 15; 25; 35; 45.

Önemli ayrım: TSA sorusu **bakım verene** sorulur. Hesap ise **bakım alan** kişi başına saat gerektirir. Bant dağılımı doğrudan alıcı başına saat değildir; vekil olarak kullanılırsa bu varsayım yazılmalıdır.

---

## D. Dişsizlik ve protez gereksinimi

**Sağlık Bakanlığı, Türkiye Ağız Diş Sağlığı Profili Araştırma Raporu – 2018 (TADSAP).** Yayın No 1218, 2021; ISBN 978-975-590-833-5; 65–74 yaşta 2.210 kişi muayene edildi. Ağırlıklı yüzdeler:

| Gösterge | Değer | Konum |
|---|---|---|
| Tam dişsizlik | %27,4 (kırsal %29,4, kentsel %25,2) | s. 299, Tablo 107 |
| Hareketli protez kullanmayan | %37,6 | s. 326, Tablo 122 |
| Alt + üst total protez | %26,6 (üst total toplam %36,9; alt total %30,1) | s. 326, Tablo 122 |
| Alt + üst parsiyel protez | %12,8 | s. 326, Tablo 122 |
| Hemen tedavi ihtiyacı | %33,3 | s. 327, Tablo 123 |

"Protez kullanmayan" (%37,6) dişli kişileri de içerdiğinden protez gereksinimiyle aynı şey değildir.

**Hakemli ulusal temsilî çalışma:** Doğan ve Gökalp 2012, Arch Gerontol Geriatr 54(2):e162-6; n = 1.545, 65–74 yaş. Dişsizlik **%48,0**, fonksiyonel dentisyon %12,4. Veri toplama yılı özette yok; ikincil kaynaklar 2004 ulusal profiline dayandığını söylüyor. Dişsizlik 2004'ten 2018'e belirgin düşmüş görünüyor.

---

## E. Satın alma gücü paritesi, kur ve TÜFE

| Kalem | 2025 değeri | Kaynak |
|---|---|---|
| PPP, GSYH | 16,2036 TL/uluslararası $ | World Bank PA.NUS.PPP (güncelleme 11.11.2026; ICP kıyas yılı değil) |
| PPP, hanehalkı tüketimi | 17,7444 TL/uluslararası $ | World Bank PA.NUS.PRVT.PP |
| PPP, GSYH | 25,4594 TL/PPS (AB27 = 1) | Eurostat prc_ppp_ind_1 |
| PPP, **sağlık** (A0106) | 14,701 TL/PPS (AB27 = 1) | Eurostat prc_ppp_ind_1 |
| USD/TL ortalaması, TCMB döviz alış | 39,4985 (satış 39,5697) | TCMB günlük gösterge kurları, 249 iş günü |
| USD/TL ortalaması, World Bank | 39,4548 | World Bank PA.NUS.FCRF (çapraz kontrol) |
| TÜFE, Aralık/Aralık | %30,89 | TÜİK bülten 58294 |
| TÜFE, 12 aylık ortalama | %34,88 | TÜİK bülten 58294 |

Notlar:
- Uluslararası $ bazlı 2025 sağlık PPP'si (OECD veya WB) bulunamadı. Eurostat'ta sağlık PPP'sinin GSYH PPP'sine oranı 0,577'dir; sağlığa özgü dönüşüm gerekirse bu oran yöntemde açıkça yazılarak kullanılabilir.
- TCMB yıllık ortalaması EVDS'e anahtarsız erişilemediği için TCMB'nin günlük XML yayınlarından hesaplandı.

---

## F. Bağlam: hizmet kullanımı (TADSAP 2018, 65–74 yaş)

- Daha önce diş hekimine gitmiş olanlar: %95,5.
- Bunların %26,9'u son bir yılda, %17,9'u son 6 ayda gitmiş.
- Son ziyaret nedeni %83,4 ağrı veya sorun; yalnız %6,0 kontrol.
- Sağlık İstatistikleri Yıllığı 2023/2024 ağız-diş muayene sayıları ile ADSM/MHRS randevu bekleme süreleri **doğrulanamadı**: yıllık PDF'ine erişilemedi ve resmî bekleme süresi istatistiği bulunamadı.
- TSA 2025 bülteninde "pratisyen/uzman/diş hekiminden hizmet alanlar" tablosu var. Mikroveri elde olduğundan bu oran doğrudan hesaplanabilir.

---

## Senaryo önerileri (alt / temel / üst)

### 1. Diş bakımı paketi (2026 SUT fiyatı, TL)

Bileşenler: muayene 115,10; panoramik 213,22; protez (çene başına, akrilik tam ya da bölümlü) 2.559,15; çekim 289,98; besleme 307,06; rebazaj 443,58.

| Parametre | Alt | Temel | Üst | Gerekçe |
|---|---|---|---|---|
| Protez gereken pay (ciddi çiğneme güçlüğü olup son 12 ayda diş hekimine gitmemiş 65+) | %30 | %50 | %70 | Genel 65–74 nüfusunda dişsizlik %27,4 ve protez kullanmayan %37,6 (TADSAP 2018); 2004 dişsizliği %48. Ciddi çiğneme güçlüğü ve hizmet dışı kalma bu grubu genel nüfusa göre protez gereksinimine doğru zenginleştirir. Alt değer genel nüfus düzeyine yakın tutuldu. Oranlar yargıya dayalıdır; TSA 2025'te protez değişkeni varsa ondan türetilmelidir. |
| Protez gerekene düşen çene sayısı | 1 | 2 | 2 | Tam dişsizde iki çene. Tam ve bölümlü akrilik protezin SUT bedeli aynı olduğu için tür ayrımı fiyatı değiştirmez. |
| Panoramik | Yalnız protez gerekenlere | Herkese | Herkese | "Gerekirse" ifadesine uygun alt ve üst sınır |
| Ek işlem (protez gerekenlerde) | Yok | Yok | 2 çekim + 1 besleme | Protez öncesi çekim ve uyum ayarı |
| Fakülte payı (+%50, radyografi hariç) | Yok | Yok | Duyarlılık | Hizmetin ne kadarının fakültede verildiği doğrulanamadı |
| SGK net | Brüt bedel | Bedel − %10 protez katılım payı | Bedel | Katılım payının düşülmesi yöntem tercihi |

Fiyat yılı önerisi: Bütçe etkisi ileriye dönük olduğundan **2026 TL**. 2025 TL gerekiyorsa SUT fiyatları ya 1/1,20 ile (A11; beş kodda doğrulanan oran) ya da TÜFE ile geri taşınabilir. Seçim yöntemde belirtilmelidir.

### 2. Bakım saati (haftalık, atfedilebilir bakım alan başına)

| | Alt | Temel | Üst | Gerekçe |
|---|---|---|---|---|
| Saat/hafta | 7,5 | 16 | 33,6 | Alt: TSA 5–10 bandının orta noktası; AB'de bakımın %54'ü <10 saat. Temel: AB ortalaması 16 saat (Ecorys) ≈ TSA 10–20 orta noktası. Üst: Türkiye klinik örneği 4,8 saat/gün × 7 (Bölüktaş 2021); Akış'taki 35–50 saat/hafta aralığının alt ucuyla uyumlu. |

Alternatif: TSA 2025 bant dağılımıyla bant alt sınırı / orta noktası / üst sınırı ağırlıklandırılabilir. ≥40 bandı için üst sınır olarak 56 (8 saat × 7) önerilebilir; bu, Gok Metin'deki >8 saat/gün eşiğine dayanır.

### 3. Saatlik yerine koyma ücreti

| Fiyat yılı | Alt | Temel | Üst |
|---|---|---|---|
| **2025** (TSA referans yılıyla aynı; tüm değerler doğrulanmış) | 115,58 (brüt asgari ücret/225) | 141,87 (indirimsiz işveren maliyeti/225) | 161,92 (ILOSTAT ISCO-5 ortalama saatlik kazanç) |
| **2026** | 146,80 | 181,67 (2 puan destekli: 178,73) | Doğrulanmış 2026 piyasa ücreti yok |

2026 üst senaryosu için türetme seçeneği: 2025 ISCO-5 değeri × asgari ücret artışı (33.030 / 26.005,5 = 1,270) ≈ 205,7. Bu değer doğrulanmış değildir; kullanılırsa türetildiği yazılmalıdır.

Öneri: Bakım değerini 2025 TL ile hesaplayıp ortak yıla asgari ücret artışı ya da TÜFE ile taşımak. Diş tarafını 2026 TL ile vermek. Uluslararası karşılaştırmada 2025 PPP (WB GSYH: 16,20) kullanmak.

---

## Kaynakların güvenilirlik ve güncellik değerlendirmesi

| Kaynak | Tür | Güvenilirlik | Güncellik |
|---|---|---|---|
| Resmî Gazete (SUT Ek-4, SHFK 2025/10, AÜTK kararları) | Birincil, resmî | Çok yüksek. Taranmış PDF olduğundan değerler sayfa görüntüsünden elle okundu; sayıların hepsi sayfa görüntüsüyle karşılaştırıldı. | 2026, güncel |
| mevzuat.gov.tr birleşik SUT, 5510, 4447, 4857 | Birincil, resmî konsolide | Çok yüksek | SUT 02.10.2026'ya kadar işlenmiş; sonrası RG taramasıyla kontrol edildi |
| Yargıtay 9. HD kararı (Çalışma ve Toplum yayını) | Yargı kararı (yayımlanmış metin) | Yüksek | Kasım 2025 |
| TÜİK bültenleri (TÜFE, Kazanç Yapısı, Zaman Kullanım) | Birincil, resmî istatistik | Çok yüksek | 2025-2026 |
| ILOSTAT (TÜİK HİA'nın ILO işlemesi) | Uluslararası, resmî mikroveriden | Yüksek. Meslek kırılımı kaba (1 hane). | 2025 |
| World Bank WDI, Eurostat PPP | Uluslararası resmî | Yüksek. 2025 PPP'leri ekstrapolasyon veya ön tahmin niteliğinde. | Kasım/Temmuz 2026 |
| TCMB günlük kur XML | Birincil | Çok yüksek. Ortalama tarafımdan hesaplandı; WB değeriyle %0,1 içinde. | 2025 |
| TADSAP 2018 (Sağlık Bakanlığı) | Birincil ulusal anket | Yüksek | Veri 2018; yaşlı |
| Doğan ve Gökalp 2012 | Hakemli, ulusal temsilî | Yüksek | Eski veri (2004 dönemi) |
| Bölüktaş 2021; Gok Metin 2019 | Hakemli, tek merkez/il | Orta. Seçilmiş klinik örneklem. | 2017-2021 |
| Akış 2021 (derleme aracılığıyla) | Nitel, ikincil aktarım | Düşük–orta | 2021 |
| Ecorys 2021; OECD 2022 | AB/OECD raporu | Yüksek. Türkiye dışı. | Veri 2014-2016 |
| alomaliye.com, KPMG | İkincil mevzuat/vergi sitesi | Orta–yüksek. Rakamlar resmî metin ve hesapla tutarlı. | 2025-2026 |
| Lexpera, saglikaktuel (RG metin kopyaları) | İkincil metin kopyası | Orta–yüksek. Yalnız değişiklik kapsamını teyit için kullanıldı. | 2024-2026 |

---

## Doğrulanamayanlar

1. 2025 yılı SUT EK-2/Ç puan/TL değerleri (401010, 401080, 404010, 404020, 404060, 404080, 405010). A11'deki 1,20 oranı yalnız beş başka kodda doğrulandı.
2. 1.1–30.6.2026 döneminin diş hekimi muayenesi katılım payı tutarları (yalnız ikincil kaynakta 26 TL görüldü).
3. 2025'te 4 puanlık Hazine desteğinin başladığı ay.
4. ISCO-08 53/5322 (kişisel bakım çalışanları) ortalama saatlik veya aylık kazancı. TÜİK tablo dosyası otomatik erişime kapalıydı; yalnız ana grup 5 bulundu.
5. Türkiye'de bakım alan yaşlı başına haftalık bakım saati için ulusal temsilî bir tahmin. Yalnız klinik ve nitel örneklemler bulundu.
6. Akış (2021) birincil makalesi (35–50 saat/hafta). Değer yalnız derlemedeki aktarımdan görüldü.
7. Uluslararası $ bazlı 2025 sağlık PPP'si (OECD/WB).
8. Sağlık İstatistikleri Yıllığı 2023/2024 ağız-diş muayene sayıları ve 65+ diş hizmeti kullanımı.
9. ADSM/MHRS diş randevu bekleme süreleri.

## Erişim notları

- RG ekleri taranmış görüntü PDF'leridir. Ek-4 sayfaları yüksek çözünürlükte görüntülenip okundu.
- TÜİK veri portalı JavaScript gerektiriyor. Bültenler tarayıcıyla okundu; Zaman Kullanım tablosu doğrudan indirildi.
- TDB sitesi (tdb.org.tr) PDF isteklerine HTML döndürdüğü için TDB kopyaları kullanılmadı.
