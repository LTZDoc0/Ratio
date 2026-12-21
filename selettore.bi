
Const SEL_W = 1700
Const SEL_H = 960
Const SEL_SX = 12
Const SEL_SW = 360
Const SEL_CX = 388
Const SEL_CW = 750
Const SEL_DX = 1152
Const SEL_DW = 536
Const SEL_MINI_W = 220
Const SEL_MINI_H = 150
Const SEL_CELLA_W = 240
Const SEL_CELLA_H = 226
Const SEL_COLONNE = 3
Const SEL_BARRA = 20
Const SEL_VOCE_GRUPPO = 32

Const IDC_SEL_CERCA = 7101
Const IDC_SEL_GRUPPI = 7102
Const IDC_SEL_AZZERA = 7103
Const IDC_SEL_CONTO = 7104
Const IDC_SEL_GRIGLIA = 7105
Const IDC_SEL_PREC = 7106
Const IDC_SEL_SUCC = 7107
Const IDC_SEL_PAGINA = 7108
Const IDC_SEL_TITOLO = 7109
Const IDC_SEL_V_FOTO = 7110
Const IDC_SEL_V_PIN = 7111
Const IDC_SEL_V_SCHEMA = 7112
Const IDC_SEL_V_DATI = 7113
Const IDC_SEL_DETTAGLIO = 7114
Const IDC_SEL_PDF_PIN = 7115
Const IDC_SEL_PDF_SCHEMA = 7116
Const IDC_SEL_DATASHEET = 7117
Const IDC_SEL_CREA_PDF = 7118
Const IDC_SEL_TIPO = 7119
Const IDC_SEL_CREA = 7120
Const IDC_SEL_CHIUDI = 7121
Const IDC_SEL_INDIETRO = 7122
Const IDC_SEL_AVANTI = 7123
Const IDC_SEL_MODIFICA = 7124
Const IDC_SEL_NUOVA = 7125
Const IDC_SEL_TAB_PREC = 7126
Const IDC_SEL_TAB_SUCC = 7127
Const IDC_SEL_ET_TIPO = 7128
Const IDC_SEL_USA = 7129
Const IDM_SCHEDE = 1013
Const IDC_SEL_FILTRO0 = 7400

Const IDC_ED_GRUPPI = 7801
Const IDC_ED_SCHEDA = 7802
Const IDC_ED_MICRO = 7803
Const IDC_ED_SALVA = 7804
Const IDC_ED_ANNULLA = 7805
Const IDC_ED_CAMPO = 7806
Const IDC_ED_TITOLO = 7807
Const IDC_ED_AGGIORNA = 7808
Const IDC_ED_CARICA = 7809
Const IDC_ED_CAMPO0 = 8000

Const IDC_AC_CHIAVE = 7901
Const IDC_AC_IT = 7902
Const IDC_AC_EN = 7903
Const IDC_AC_TIPO = 7904
Const IDC_AC_DOVE = 7905
Const IDC_AC_GRUPPO = 7906
Const IDC_AC_UNITA = 7907
Const IDC_AC_VALORI = 7908

Const IDC_SETUP_DB_EDITOR = 7951
Const IDC_SETUP_DB_AGGIORNA = 7952
Const IDC_SETUP_DB_CARICA = 7953
Const IDC_SETUP_DB_URL = 7954
Const IDC_SETUP_DB_INFO = 7955

Const SEL_URL_DB = "https://github.com/LTZ/ratio/releases/latest/download/ratio_db.zip"
Const IDC_P_SFOGLIA_SCHEDE = 7130

Const IDC_IN_SCHEDE = 2109
Const IDC_IN_ESEMPI = 2110
Const SEL_REC_W = 210
Const SEL_REC_H = 172
Const SEL_REC_GAP = 12
Const SEL_REC_COL = 4
Const SEL_REC_APRI = 1
Const WM_SEL_APPLICA = WM_APP + 191
Declare Sub SelSfogliaPerProgetto()
Declare Sub SelSfogliaDalMenu()
Declare Sub SelAggiornaUsa(ByVal b As Long)
Declare Sub SelApplicaScelta(ByVal conferma As Boolean)
Declare Sub SelDaInizio()
Declare Sub SelDopoCreazioneProgetto(ByVal hWin As HWND)
Declare Function SelCreaPulsanteInizio(ByVal genitore As HWND, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long) As HWND
Declare Sub SelRecentiPrepara(percorsi() As String, schede() As String, codici() As String, ByVal n As Long)
Declare Function SelRecentiCrea(ByVal genitore As HWND, ByVal x As Long, ByVal y As Long) As HWND
Declare Function SelRecentiAltezza(ByVal n As Long) As Long
Declare Sub SelRecentiLibera()
Declare Sub SelCreaPaginaSetup(ByVal pagina As Long)
Declare Sub SelComandoSetup(ByVal id As Long)
