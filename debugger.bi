Const WM_DBG_DATI = WM_APP + 154
Const MARK_BP = 3
Const MARK_PC = 4
Const MARK_PCRIGA = 5
Const SCN_MARGINCLICK_DBG = 2010
Const IDM_DBG_AVVIA = 2740
Const IDM_DBG_PAUSA = 2741
Const IDM_DBG_PASSO = 2742
Const IDM_DBG_ENTRA = 2743
Const IDM_DBG_ESCI = 2744
Const IDM_DBG_FERMA = 2745
Const IDM_DBG_BP = 2746
Const IDM_DBG_TOGLI_BP = 2747
Const IDM_DBG_FINESTRA = 2748

Type DbgSciNotifica
    nmhdr As NMHDR
    position As Integer
    ch As Long
    modifiers As Long
    modificationType As Long
    testo As ZString Ptr
    lunghezza As Integer
    righeAggiunte As Integer
    messaggio As Long
    wParam As UInteger
    lParam As Integer
    riga As Integer
    foldNow As Long
    foldPrev As Long
    margine As Long
End Type

Dim Shared stmForzaDebug As Boolean
Dim Shared stmUltimoOk As Boolean
Dim Shared dbgDopoCompila As Boolean
Dim Shared hDbg As HWND

Declare Sub DbgHostInvia(ByRef t As String)
Declare Sub DbgHostAggiorna()
Declare Sub DbgHostCorre()
Declare Sub DbgHostFermo()
Declare Sub DbgHostErrore(ByRef t As String)
Declare Sub DbgHostAvviso(ByRef t As String)
Declare Sub DbgHostSpostaBp(ByVal i As Long)
Declare Sub DbgHostMostraFrame(ByVal k As Long)
Declare Sub DbgChiediVariabili()
Declare Sub DbgChiediRegistri()
Declare Sub DbgEseguiCoda1(ByRef c As String)
Declare Sub DbgRisposta(ByRef scopo As String, ByRef classe As String, ByRef resto As String)
Declare Sub DbgFermato(ByRef riga As String)
Declare Sub DbgPasso(ByRef scopo As String, ByRef riga As String)

Declare Sub DbgAvvia()
Declare Sub DbgFerma()
Declare Sub DbgComandoMenu(ByVal id As Long)
Declare Sub DbgDati(ByVal quale As WPARAM, ByVal gen As LPARAM)
Declare Sub DbgSalvaMarcatori()
Declare Sub DbgApplicaMarcatori()
Declare Sub DbgToggleRiga(ByVal riga0 As Long)
Declare Sub DbgDopoCompilazione()
Declare Sub DbgCompilazioneFallita()
Declare Sub DbgDefinisciMarcatori()
Declare Sub DbgCreaFinestra()
Declare Sub FineLavoroStmCorpo()

Const IDM_SEGNALA = 2749
Declare Sub ComandoSegnala()
