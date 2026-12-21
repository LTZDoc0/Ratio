
Const WM_MPY_FINE = WM_APP + 152
Const WM_MPY_FW_FINE = WM_APP + 153
Const IDC_P_TIPO_MPY = 3294
Const IDM_MPY_INSTALLA = 2736

Dim Shared mpyScheda As String
Dim Shared mpyN As Long
Dim Shared mpyId() As String
Dim Shared mpyNomi() As String
Dim Shared mpyOsserva As Boolean
Declare Sub CarattereScrittoMpy(ByVal ch As Long)

Declare Function ProgettoMicroPython() As Boolean
Declare Function TestoNuovoMpy() As String
Declare Sub MpyCaricaSchede()
Declare Function MpyIndice(ByRef id As String) As Long
Declare Function MpyNomeScheda(ByRef id As String) As String
Declare Function MpyFamiglia(ByRef id As String) As String
Declare Function MpySerie(ByRef id As String) As String
Declare Sub ComandoEseguiMpy(ByVal autorun As Boolean)
Declare Sub ComandoFermaMpy()
Declare Sub ComandoInstallaMpy()
Declare Sub FineMpy()
Declare Sub FineInstallaMpy()
Declare Function MpyVerifica() As Boolean
Declare Sub OsservaUscitaMpy(ByRef dati As String)
Declare Function MpyParoleChiave() As String
Declare Function MpyParoleModuli() As String
Declare Sub CompletamentoMpy(ByVal sempre As Boolean)
Declare Sub ScandisciMpy(ByRef testo As String)
Declare Function ApreBloccoMpy(ByRef riga As String) As Boolean
Declare Function MpyFirmwareSim(ByRef errore As String) As String
Declare Sub MpySimAvvia()
Declare Function MpySimFiltra(ByRef dati As String) As String
Declare Function MpyChipSim() As String
