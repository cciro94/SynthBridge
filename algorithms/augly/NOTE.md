# AugLy (immagini): note

## Scelte
- Algoritmo: AugLy (Papakipos e Bitton, 2022, arXiv:2201.06494), solo
  trasformazioni per immagini: rotazione, luminosità, contrasto, sfocatura,
  rumore casuale. Lo specchio orizzontale è disponibile ma disattivato di
  default.
- Il bilanciamento e la scelta casuale delle intensità sono nell'adapter,
  non in AugLy. Ogni immagine nuova parte da un'immagine reale della classe
  da potenziare (con ripetizione) e riceve trasformazioni con probabilità
  `p_apply`.
- Con bilanciamento attivo le immagini nuove sono distribuite in proporzione
  al deficit di ogni classe rispetto alla maggiore; generando un numero
  pari alla somma dei deficit (stampato nel log) tutte le classi si
  equivalgono.
- Parametri usati negli esperimenti: rotazione 15°, luminosità e contrasto
  ±0,3, sfocatura 1,0, rumore 0,003, p_apply 0,7, seed 42.

## Limiti
- AugLy produce varianti delle immagini esistenti, non immagini nuove:
  la diversità cala se si generano molte immagini per sorgente.
- Le intensità non sono calibrate su immagini mediche.
- Dipendenza di sistema su macOS: `libmagic` (`brew install libmagic`).
- Non testato con dati tabellari.

## Tempi osservati (ambiente locale, macOS)
- 30 immagini: 1,5 s; 2.655 immagini (Food-11): 15,8 s;
  2.920 (Vehicle): 16,5 s; 3.920 (COVID-19): 34,3 s;
  828 (TrashNet): 6,0 s ; 2.027 (Chest X-Ray): 14.9 s.