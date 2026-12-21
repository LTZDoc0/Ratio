Const IDC_LA_PORTA = 7860
Const IDC_LA_AGGIORNA = 7861
Const IDC_LA_FREQ = 7862
Const IDC_LA_CANALI = 7863
Const IDC_LA_CAMPIONI = 7864
Const IDC_LA_PRE = 7865
Const IDC_LA_TRIG = 7866
Const IDC_LA_PIN = 7867
Const IDC_LA_PATTERN = 7868
Const IDC_LA_PROGRAMMA = 7869
Const IDC_LA_STATO = 7870
Const IDC_LA_ET0 = 7871
Const LA_MSG_FINE = WM_APP + 150
Const LA_MSG_STATO = WM_APP + 151

Declare Sub LaPreparaFinestra(ByVal hWin As HWND)
Declare Function LaComando(ByVal id As Long, ByVal notifica As Long) As Boolean
Declare Sub LaDatiArrivati()
Declare Sub LaMostraStato()
Declare Sub LaDisponi()
Declare Sub LaChiudi()
Declare Sub ComandoAnalizzatoreReale()
Declare Sub LaAggiornaAbilitati()
Declare Sub SalvaImpostazioniLa()
