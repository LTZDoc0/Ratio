Const ST_MAXC = 160
Const ST_MAXR = 80
Const ST_STORIA = 2000

Const IDC_ST_RAW = 7901
Const IDC_ST_VT = 7902
Const IDC_ST_INVIO = 7903
Const IDC_ST_ECO = 7904
Const IDC_ST_PULISCI = 7905
Const IDC_ST_FINESTRA = 7906
Const IDC_ST_AREA = 7907
Const IDC_ST_LBLINVIO = 7908

Dim Shared stCar(0 To ST_MAXR - 1, 0 To ST_MAXC - 1) As UByte
Dim Shared stAttr(0 To ST_MAXR - 1, 0 To ST_MAXC - 1) As UShort
Dim Shared stCol As Long = 48
Dim Shared stRig As Long = 24
Dim Shared stCx As Long
Dim Shared stCy As Long
Dim Shared stAttrCorr As UShort = 7
Dim Shared stA As Long
Dim Shared stB As Long
Dim Shared stSalvaX As Long
Dim Shared stSalvaY As Long
Dim Shared stSalvaA As UShort
Dim Shared stStato As Long
Dim Shared stParam As String
Dim Shared stCursoreVisibile As Boolean = True
Dim Shared stACapoPendente As Boolean
Dim Shared stStoria(0 To ST_STORIA - 1) As String
Dim Shared stStoriaN As Long
Dim Shared stStoriaTesta As Long
Dim Shared stVista As Long
Dim Shared stModo As Long = 1
Dim Shared stInvio As Long = 0
Dim Shared stEco As Boolean
Dim Shared hStPannello As HWND
Dim Shared hStFin As HWND
Dim Shared hStFinArea As HWND
Dim Shared stCw As Long = 7
Dim Shared stCh As Long = 15
Dim Shared stSelAttiva As Boolean
Dim Shared stSelL1 As Long
Dim Shared stSelC1 As Long
Dim Shared stSelL2 As Long
Dim Shared stSelC2 As Long
Dim Shared stTrascina As Boolean
Dim Shared stClasse As ZString * 32 = "RatioSimTerm"
Dim Shared stClasseFin As ZString * 32 = "RatioSimTermFin"
Dim Shared stLampo As Boolean
Dim Shared stUltimoCr As Boolean

Function StColore(ByVal n As Long) As Long
    Select Case n And 15
        Case 0
            Return Colore(20, 20, 24)
        Case 1
            Return Colore(205, 49, 49)
        Case 2
            Return Colore(13, 188, 121)
        Case 3
            Return Colore(229, 229, 16)
        Case 4
            Return Colore(36, 114, 200)
        Case 5
            Return Colore(188, 63, 188)
        Case 6
            Return Colore(17, 168, 205)
        Case 7
            Return Colore(210, 210, 210)
        Case 8
            Return Colore(102, 102, 102)
        Case 9
            Return Colore(241, 76, 76)
        Case 10
            Return Colore(35, 209, 139)
        Case 11
            Return Colore(245, 245, 67)
        Case 12
            Return Colore(59, 142, 234)
        Case 13
            Return Colore(214, 112, 214)
        Case 14
            Return Colore(41, 184, 219)
    End Select
    Return Colore(240, 240, 240)
End Function

Sub StPulisciRiga(ByVal r As Long, ByVal da As Long, ByVal a As Long)
    If r < 0 OrElse r >= stRig Then
        Exit Sub
    End If
    If da < 0 Then
        da = 0
    End If
    If a > stCol - 1 Then
        a = stCol - 1
    End If
    For c As Long = da To a
        stCar(r, c) = 32
        stAttr(r, c) = stAttrCorr And &h00F0
    Next
End Sub

Sub StAllaStoria(ByVal r As Long)
    Dim t As String = Space(stCol)
    For c As Long = 0 To stCol - 1
        t[c] = stCar(r, c)
    Next
    stStoria(stStoriaTesta) = RTrim(t)
    stStoriaTesta = (stStoriaTesta + 1) Mod ST_STORIA
    If stStoriaN < ST_STORIA Then
        stStoriaN += 1
    End If
    If stVista > 0 AndAlso stVista < stStoriaN Then
        stVista += 1
    End If
End Sub

Sub StScorriSu(ByVal alto As Long, ByVal basso As Long)
    If alto = 0 AndAlso basso = stRig - 1 Then
        StAllaStoria(0)
    End If
    For r As Long = alto To basso - 1
        For c As Long = 0 To stCol - 1
            stCar(r, c) = stCar(r + 1, c)
            stAttr(r, c) = stAttr(r + 1, c)
        Next
    Next
    StPulisciRiga(basso, 0, stCol - 1)
End Sub

Sub StScorriGiu(ByVal alto As Long, ByVal basso As Long)
    For r As Long = basso To alto + 1 Step -1
        For c As Long = 0 To stCol - 1
            stCar(r, c) = stCar(r - 1, c)
            stAttr(r, c) = stAttr(r - 1, c)
        Next
    Next
    StPulisciRiga(alto, 0, stCol - 1)
End Sub

Sub StAvanzaRiga()
    If stCy = stB Then
        StScorriSu(stA, stB)
    ElseIf stCy < stRig - 1 Then
        stCy += 1
    End If
End Sub

Sub StReset()
    stAttrCorr = 7
    For r As Long = 0 To stRig - 1
        StPulisciRiga(r, 0, stCol - 1)
    Next
    stCx = 0
    stCy = 0
    stA = 0
    stB = stRig - 1
    stStato = 0
    stParam = ""
    stCursoreVisibile = True
    stACapoPendente = False
End Sub

Sub StPulisci()
    stStoriaN = 0
    stStoriaTesta = 0
    stVista = 0
    stSelAttiva = False
    StReset()
End Sub

Sub StMetti(ByVal ch As Long)
    If stACapoPendente Then
        stACapoPendente = False
        stCx = 0
        StAvanzaRiga()
    End If
    stCar(stCy, stCx) = ch
    stAttr(stCy, stCx) = stAttrCorr
    If stCx >= stCol - 1 Then
        stACapoPendente = True
    Else
        stCx += 1
    End If
End Sub

Function StPar(p() As Long, ByVal n As Long, ByVal i As Long, ByVal predef As Long) As Long
    If i >= n OrElse p(i) <= 0 Then
        Return predef
    End If
    Return p(i)
End Function

Sub StInviaTesto(ByRef t As String)
    If smH = NULL OrElse Len(t) = 0 Then
        Exit Sub
    End If
    rsfUartScrivi(smH, Cast(UByte Ptr, StrPtr(t)), Len(t))
End Sub

Sub StSgr(p() As Long, ByVal n As Long)
    If n = 0 Then
        stAttrCorr = 7
        Exit Sub
    End If
    For i As Long = 0 To n - 1
        Dim v As Long = p(i)
        Dim fg As Long = stAttrCorr And 15
        Dim bg As Long = (stAttrCorr Shr 4) And 15
        Dim fl As Long = stAttrCorr And &hFF00
        Select Case v
            Case 0
                fg = 7
                bg = 0
                fl = 0
            Case 1
                fl = fl Or &h100
            Case 4
                fl = fl Or &h200
            Case 7
                fl = fl Or &h400
            Case 22
                fl = fl And Not &h100
            Case 24
                fl = fl And Not &h200
            Case 27
                fl = fl And Not &h400
            Case 30 To 37
                fg = v - 30
            Case 39
                fg = 7
            Case 40 To 47
                bg = v - 40
            Case 49
                bg = 0
            Case 90 To 97
                fg = v - 90 + 8
            Case 100 To 107
                bg = v - 100 + 8
        End Select
        stAttrCorr = CUShort(fl Or (bg Shl 4) Or fg)
    Next
End Sub

Sub StCsi(ByVal finale As Long)
    Dim privato As Boolean = CBool(Left(stParam, 1) = "?")
    Dim testo As String = IIf(privato, Mid(stParam, 2), stParam)
    Dim p(0 To 15) As Long
    Dim n As Long = 0
    If testo <> "" Then
        Dim resto As String = testo & ";"
        Do While resto <> "" AndAlso n < 16
            Dim k As Long = InStr(resto, ";")
            p(n) = ValInt(Left(resto, k - 1))
            n += 1
            resto = Mid(resto, k + 1)
        Loop
    End If
    stACapoPendente = False
    Select Case Chr(finale)
        Case "A"
            stCy -= StPar(p(), n, 0, 1)
            If stCy < 0 Then
                stCy = 0
            End If
        Case "B"
            stCy += StPar(p(), n, 0, 1)
            If stCy > stRig - 1 Then
                stCy = stRig - 1
            End If
        Case "C"
            stCx += StPar(p(), n, 0, 1)
            If stCx > stCol - 1 Then
                stCx = stCol - 1
            End If
        Case "D"
            stCx -= StPar(p(), n, 0, 1)
            If stCx < 0 Then
                stCx = 0
            End If
        Case "E"
            stCy = IIf(stCy + StPar(p(), n, 0, 1) > stRig - 1, stRig - 1, stCy + StPar(p(), n, 0, 1))
            stCx = 0
        Case "F"
            stCy = IIf(stCy - StPar(p(), n, 0, 1) < 0, 0, stCy - StPar(p(), n, 0, 1))
            stCx = 0
        Case "G", "`"
            stCx = StPar(p(), n, 0, 1) - 1
        Case "d"
            stCy = StPar(p(), n, 0, 1) - 1
        Case "H", "f"
            stCy = StPar(p(), n, 0, 1) - 1
            stCx = StPar(p(), n, 1, 1) - 1
        Case "J"
            Dim m As Long = IIf(n > 0, p(0), 0)
            If m = 0 Then
                StPulisciRiga(stCy, stCx, stCol - 1)
                For r As Long = stCy + 1 To stRig - 1
                    StPulisciRiga(r, 0, stCol - 1)
                Next
            ElseIf m = 1 Then
                For r As Long = 0 To stCy - 1
                    StPulisciRiga(r, 0, stCol - 1)
                Next
                StPulisciRiga(stCy, 0, stCx)
            Else
                For r As Long = 0 To stRig - 1
                    StPulisciRiga(r, 0, stCol - 1)
                Next
            End If
        Case "K"
            Dim m As Long = IIf(n > 0, p(0), 0)
            If m = 0 Then
                StPulisciRiga(stCy, stCx, stCol - 1)
            ElseIf m = 1 Then
                StPulisciRiga(stCy, 0, stCx)
            Else
                StPulisciRiga(stCy, 0, stCol - 1)
            End If
        Case "X"
            StPulisciRiga(stCy, stCx, stCx + StPar(p(), n, 0, 1) - 1)
        Case "P"
            Dim q As Long = StPar(p(), n, 0, 1)
            For c As Long = stCx To stCol - 1
                If c + q < stCol Then
                    stCar(stCy, c) = stCar(stCy, c + q)
                    stAttr(stCy, c) = stAttr(stCy, c + q)
                Else
                    stCar(stCy, c) = 32
                    stAttr(stCy, c) = stAttrCorr And &h00F0
                End If
            Next
        Case "@"
            Dim q As Long = StPar(p(), n, 0, 1)
            For c As Long = stCol - 1 To stCx Step -1
                If c - q >= stCx Then
                    stCar(stCy, c) = stCar(stCy, c - q)
                    stAttr(stCy, c) = stAttr(stCy, c - q)
                Else
                    stCar(stCy, c) = 32
                    stAttr(stCy, c) = stAttrCorr And &h00F0
                End If
            Next
        Case "L"
            If stCy >= stA AndAlso stCy <= stB Then
                For q As Long = 1 To StPar(p(), n, 0, 1)
                    StScorriGiu(stCy, stB)
                Next
            End If
        Case "M"
            If stCy >= stA AndAlso stCy <= stB Then
                For q As Long = 1 To StPar(p(), n, 0, 1)
                    For r As Long = stCy To stB - 1
                        For c As Long = 0 To stCol - 1
                            stCar(r, c) = stCar(r + 1, c)
                            stAttr(r, c) = stAttr(r + 1, c)
                        Next
                    Next
                    StPulisciRiga(stB, 0, stCol - 1)
                Next
            End If
        Case "S"
            For q As Long = 1 To StPar(p(), n, 0, 1)
                StScorriSu(stA, stB)
            Next
        Case "T"
            For q As Long = 1 To StPar(p(), n, 0, 1)
                StScorriGiu(stA, stB)
            Next
        Case "m"
            StSgr(p(), n)
        Case "r"
            stA = StPar(p(), n, 0, 1) - 1
            stB = StPar(p(), n, 1, stRig) - 1
            If stA < 0 OrElse stA >= stRig Then
                stA = 0
            End If
            If stB <= stA OrElse stB >= stRig Then
                stB = stRig - 1
            End If
            stCx = 0
            stCy = 0
        Case "s"
            stSalvaX = stCx
            stSalvaY = stCy
        Case "u"
            stCx = stSalvaX
            stCy = stSalvaY
        Case "h", "l"
            If privato AndAlso n > 0 AndAlso p(0) = 25 Then
                stCursoreVisibile = CBool(finale = Asc("h"))
            End If
        Case "n"
            If n > 0 AndAlso p(0) = 6 Then
                StInviaTesto(Chr(27) & "[" & (stCy + 1) & ";" & (stCx + 1) & "R")
            ElseIf n > 0 AndAlso p(0) = 5 Then
                StInviaTesto(Chr(27) & "[0n")
            End If
        Case "c"
            StInviaTesto(Chr(27) & "[?1;0c")
    End Select
    If stCx < 0 Then
        stCx = 0
    End If
    If stCx > stCol - 1 Then
        stCx = stCol - 1
    End If
    If stCy < 0 Then
        stCy = 0
    End If
    If stCy > stRig - 1 Then
        stCy = stRig - 1
    End If
End Sub

Sub StMettiTesto(ByRef t As String)
    For k As Long = 1 To Len(t)
        StMetti(Asc(t, k))
    Next
End Sub

Sub StElaboraByte(ByVal ch As Long)
    If stModo = 0 Then
        Select Case ch
            Case 10
                If stUltimoCr = False Then
                    stACapoPendente = False
                    stCx = 0
                    StAvanzaRiga()
                End If
                stUltimoCr = False
            Case 13
                stACapoPendente = False
                stCx = 0
                StAvanzaRiga()
                stUltimoCr = True
            Case 9
                stUltimoCr = False
                Do
                    StMetti(32)
                Loop While (stCx Mod 8) <> 0 AndAlso stACapoPendente = False
            Case Is < 32, 127
                stUltimoCr = False
                StMettiTesto("<" & Hex(ch, 2) & ">")
            Case Else
                stUltimoCr = False
                StMetti(ch)
        End Select
        Exit Sub
    End If
    Select Case stStato
        Case 0
            Select Case ch
                Case 27
                    stStato = 1
                Case 13
                    stACapoPendente = False
                    stCx = 0
                Case 10, 11, 12
                    stACapoPendente = False
                    StAvanzaRiga()
                Case 8
                    stACapoPendente = False
                    If stCx > 0 Then
                        stCx -= 1
                    End If
                Case 9
                    stACapoPendente = False
                    stCx = ((stCx \ 8) + 1) * 8
                    If stCx > stCol - 1 Then
                        stCx = stCol - 1
                    End If
                Case 7, 0, 127
                Case Is < 32
                Case Else
                    StMetti(ch)
            End Select
        Case 1
            stStato = 0
            Select Case Chr(ch)
                Case "["
                    stStato = 2
                    stParam = ""
                Case "]"
                    stStato = 3
                Case "c"
                    StReset()
                Case "7"
                    stSalvaX = stCx
                    stSalvaY = stCy
                    stSalvaA = stAttrCorr
                Case "8"
                    stCx = stSalvaX
                    stCy = stSalvaY
                    stAttrCorr = stSalvaA
                Case "D"
                    StAvanzaRiga()
                Case "E"
                    stCx = 0
                    StAvanzaRiga()
                Case "M"
                    If stCy = stA Then
                        StScorriGiu(stA, stB)
                    ElseIf stCy > 0 Then
                        stCy -= 1
                    End If
                Case "(", ")"
                    stStato = 4
            End Select
        Case 2
            If ch >= &h40 AndAlso ch <= &h7E Then
                stStato = 0
                StCsi(ch)
            ElseIf Len(stParam) < 40 Then
                stParam &= Chr(ch)
            Else
                stStato = 0
            End If
        Case 3
            If ch = 7 OrElse ch = 27 Then
                stStato = 0
            End If
        Case 4
            stStato = 0
    End Select
End Sub

Sub StElabora(ByVal dati As UByte Ptr, ByVal n As Long)
    For k As Long = 0 To n - 1
        StElaboraByte(dati[k])
    Next
    If n > 0 Then
        If stVista > 0 Then
            stVista = 0
        End If
        StAggiorna()
    End If
End Sub

Sub StScriviLocale(ByRef t As String)
    StElabora(Cast(UByte Ptr, StrPtr(t)), Len(t))
End Sub

Function StAreaAttiva() As HWND
    If hStFinArea <> NULL Then
        Return hStFinArea
    End If
    Return hStPannello
End Function

Sub StAggiorna()
    If hStFinArea <> NULL Then
        InvalidateRect(hStFinArea, NULL, FALSE)
    End If
    If hStPannello <> NULL Then
        InvalidateRect(hStPannello, NULL, FALSE)
    End If
End Sub

Sub StRidimensiona(ByVal c As Long, ByVal r As Long)
    If c < 10 Then
        c = 10
    End If
    If r < 4 Then
        r = 4
    End If
    If c > ST_MAXC Then
        c = ST_MAXC
    End If
    If r > ST_MAXR Then
        r = ST_MAXR
    End If
    If c = stCol AndAlso r = stRig Then
        Exit Sub
    End If
    Dim spost As Long = 0
    If stCy > r - 1 Then
        spost = stCy - (r - 1)
        For q As Long = 0 To spost - 1
            Dim vecchiaCol As Long = stCol
            StAllaStoria(q)
        Next
    End If
    Dim nc(0 To ST_MAXR - 1, 0 To ST_MAXC - 1) As UByte
    Dim na(0 To ST_MAXR - 1, 0 To ST_MAXC - 1) As UShort
    For y As Long = 0 To r - 1
        For x As Long = 0 To c - 1
            Dim sy As Long = y + spost
            If sy < stRig AndAlso x < stCol Then
                nc(y, x) = stCar(sy, x)
                na(y, x) = stAttr(sy, x)
            Else
                nc(y, x) = 32
                na(y, x) = 0
            End If
        Next
    Next
    For y As Long = 0 To ST_MAXR - 1
        For x As Long = 0 To ST_MAXC - 1
            stCar(y, x) = nc(y, x)
            stAttr(y, x) = na(y, x)
        Next
    Next
    stCy -= spost
    stCol = c
    stRig = r
    stA = 0
    stB = r - 1
    If stCx > c - 1 Then
        stCx = c - 1
    End If
    If stCy > r - 1 Then
        stCy = r - 1
    End If
End Sub

Sub StMisuraCarattere()
    Dim dc As HDC = GetDC(NULL)
    Dim vb As HGDIOBJ = SelectObject(dc, smFontM)
    Dim tm As TEXTMETRIC
    GetTextMetrics(dc, @tm)
    stCw = tm.tmAveCharWidth
    stCh = tm.tmHeight
    SelectObject(dc, vb)
    ReleaseDC(NULL, dc)
    If stCw < 4 Then
        stCw = 7
    End If
    If stCh < 8 Then
        stCh = 15
    End If
End Sub

Function StRigaTesto(ByVal l As Long, ByRef attr As UShort Ptr) As String
    attr = NULL
    If l < stStoriaN Then
        Dim idx As Long = (stStoriaTesta - stStoriaN + l + ST_STORIA * 2) Mod ST_STORIA
        Return stStoria(idx)
    End If
    Dim r As Long = l - stStoriaN
    If r < 0 OrElse r >= stRig Then
        Return ""
    End If
    Dim t As String = Space(stCol)
    For c As Long = 0 To stCol - 1
        t[c] = stCar(r, c)
    Next
    attr = @stAttr(r, 0)
    Return t
End Function

Sub StOrdinaSel(ByRef l1 As Long, ByRef c1 As Long, ByRef l2 As Long, ByRef c2 As Long)
    l1 = stSelL1
    c1 = stSelC1
    l2 = stSelL2
    c2 = stSelC2
    If l2 < l1 OrElse (l2 = l1 AndAlso c2 < c1) Then
        Swap l1, l2
        Swap c1, c2
    End If
End Sub

Function StSelezionata(ByVal l As Long, ByVal c As Long) As Boolean
    If stSelAttiva = False Then
        Return False
    End If
    Dim l1 As Long
    Dim c1 As Long
    Dim l2 As Long
    Dim c2 As Long
    StOrdinaSel(l1, c1, l2, c2)
    If l < l1 OrElse l > l2 Then
        Return False
    End If
    If l = l1 AndAlso c < c1 Then
        Return False
    End If
    If l = l2 AndAlso c > c2 Then
        Return False
    End If
    Return True
End Function

Sub StDisegna(ByVal hWin As HWND, ByVal dc As HDC)
    Dim rc As RECT
    GetClientRect(hWin, @rc)
    SmRett(dc, 0, 0, rc.right, rc.bottom, StColore(0), -1)
    If hWin = hStPannello AndAlso hStFinArea <> NULL Then
        SmTesto(dc, rc.right \ 2, rc.bottom \ 2 - 8, TX("st.staccato", "Il terminale è aperto in una finestra separata."), Colore(200, 200, 200), smFontP, 1)
        Exit Sub
    End If
    Dim vb As HGDIOBJ = SelectObject(dc, smFontM)
    SetBkMode(dc, OPAQUE)
    Dim totale As Long = stStoriaN + stRig
    Dim prima As Long = totale - stRig - stVista
    If prima < 0 Then
        prima = 0
    End If
    For y As Long = 0 To stRig - 1
        Dim l As Long = prima + y
        Dim attr As UShort Ptr
        Dim t As String = StRigaTesto(l, attr)
        Dim c As Long = 0
        Do While c < stCol
            Dim a As UShort = IIf(attr <> NULL, attr[c], 7)
            Dim sel As Boolean = StSelezionata(l, c)
            Dim fine As Long = c + 1
            Do While fine < stCol
                Dim a2 As UShort = IIf(attr <> NULL, attr[fine], 7)
                If a2 <> a OrElse StSelezionata(l, fine) <> sel Then
                    Exit Do
                End If
                fine += 1
            Loop
            Dim fg As Long = a And 15
            Dim bg As Long = (a Shr 4) And 15
            If (a And &h100) <> 0 AndAlso fg < 8 Then
                fg += 8
            End If
            If (a And &h400) <> 0 Then
                Swap fg, bg
            End If
            Dim cf As Long = StColore(fg)
            Dim cb As Long = StColore(bg)
            If sel Then
                cf = Colore(255, 255, 255)
                cb = Colore(38, 79, 140)
            End If
            SetTextColor(dc, cf)
            SetBkColor(dc, cb)
            Dim pezzo As String = Mid(t & Space(stCol), c + 1, fine - c)
            TextOut(dc, 4 + c * stCw, 4 + y * stCh, StrPtr(pezzo), Len(pezzo))
            If (a And &h200) <> 0 Then
                SmLinea(dc, 4 + c * stCw, 4 + y * stCh + stCh - 2, 4 + fine * stCw, 4 + y * stCh + stCh - 2, cf, 1)
            End If
            c = fine
        Loop
    Next
    SelectObject(dc, vb)
    SetBkMode(dc, TRANSPARENT)
    If CBool(stVista = 0) AndAlso stCursoreVisibile AndAlso CBool(GetFocus() = hWin) AndAlso stLampo Then
        Dim xc As Long = 4 + stCx * stCw
        Dim yc As Long = 4 + stCy * stCh
        Dim r As RECT
        r.left = xc
        r.top = yc
        r.right = xc + stCw
        r.bottom = yc + stCh
        InvertRect(dc, @r)
    ElseIf stVista = 0 AndAlso GetFocus() <> hWin Then
        SmRett(dc, 4 + stCx * stCw, 4 + stCy * stCh, 4 + stCx * stCw + stCw, 4 + stCy * stCh + stCh, -1, Colore(150, 150, 150))
    End If
    If stVista > 0 Then
        Dim tv As String = "-" & stVista & " " & TX("st.righe", "righe")
        SmTesto(dc, rc.right - 6, 2, tv, Colore(240, 200, 80), smFontP, 2)
    End If
End Sub

Sub StPuntoCella(ByVal x As Long, ByVal y As Long, ByRef l As Long, ByRef c As Long)
    Dim totale As Long = stStoriaN + stRig
    Dim prima As Long = totale - stRig - stVista
    If prima < 0 Then
        prima = 0
    End If
    Dim r As Long = (y - 4) \ stCh
    If r < 0 Then
        r = 0
    End If
    If r > stRig - 1 Then
        r = stRig - 1
    End If
    c = (x - 4) \ stCw
    If c < 0 Then
        c = 0
    End If
    If c > stCol - 1 Then
        c = stCol - 1
    End If
    l = prima + r
End Sub

Sub StAppunti(ByRef t As String)
    If OpenClipboard(NULL) = 0 Then
        Exit Sub
    End If
    EmptyClipboard()
    Dim memoria As HGLOBAL = GlobalAlloc(GMEM_MOVEABLE, Len(t) + 1)
    If memoria <> NULL Then
        Dim q As UByte Ptr = GlobalLock(memoria)
        For i As Long = 0 To Len(t) - 1
            q[i] = t[i]
        Next
        q[Len(t)] = 0
        GlobalUnlock(memoria)
        SetClipboardData(CF_TEXT, memoria)
    End If
    CloseClipboard()
End Sub

Sub StCopia()
    If stSelAttiva = False Then
        Exit Sub
    End If
    Dim l1 As Long
    Dim c1 As Long
    Dim l2 As Long
    Dim c2 As Long
    StOrdinaSel(l1, c1, l2, c2)
    Dim t As String
    For l As Long = l1 To l2
        Dim attr As UShort Ptr
        Dim riga As String = StRigaTesto(l, attr) & Space(stCol)
        Dim da As Long = IIf(l = l1, c1, 0)
        Dim a As Long = IIf(l = l2, c2, stCol - 1)
        t &= RTrim(Mid(riga, da + 1, a - da + 1))
        If l < l2 Then
            t &= Chr(13, 10)
        End If
    Next
    StAppunti(t)
End Sub

Sub StIncolla()
    If OpenClipboard(NULL) = 0 Then
        Exit Sub
    End If
    Dim h As HANDLE = GetClipboardData(CF_TEXT)
    If h <> NULL Then
        Dim p As ZString Ptr = GlobalLock(h)
        If p <> NULL Then
            Dim t As String = *p
            GlobalUnlock(h)
            t = SostituisciTesto(t, Chr(13, 10), Chr(13))
            t = SostituisciTesto(t, Chr(10), Chr(13))
            Dim fineR As String = IIf(stInvio = 0, Chr(13), IIf(stInvio = 1, Chr(10), Chr(13, 10)))
            t = SostituisciTesto(t, Chr(13), fineR)
            StManda(t)
        End If
    End If
    CloseClipboard()
End Sub

Sub StManda(ByRef t As String)
    StInviaTesto(t)
    If stEco Then
        StScriviLocale(t)
    End If
    If stVista <> 0 Then
        stVista = 0
        StAggiorna()
    End If
End Sub

Function WndProcSt(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dcF As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim dc As HDC = CreateCompatibleDC(dcF)
            Dim bm As HBITMAP = CreateCompatibleBitmap(dcF, rc.right, rc.bottom)
            Dim vb As HGDIOBJ = SelectObject(dc, bm)
            StDisegna(hWin, dc)
            BitBlt(dcF, 0, 0, rc.right, rc.bottom, dc, 0, 0, SRCCOPY)
            SelectObject(dc, vb)
            DeleteObject(bm)
            DeleteDC(dc)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_ERASEBKGND
            Return 1
        Case WM_SIZE
            If hWin = StAreaAttiva() Then
                StRidimensiona((LOWORD(lParam) - 8) \ stCw, (HIWORD(lParam) - 8) \ stCh)
            End If
            Return 0
        Case WM_GETDLGCODE
            Return DLGC_WANTALLKEYS Or DLGC_WANTCHARS Or DLGC_WANTARROWS Or DLGC_WANTTAB
        Case WM_SETFOCUS, WM_KILLFOCUS
            InvalidateRect(hWin, NULL, FALSE)
            Return 0
        Case WM_TIMER
            If hWin <> StAreaAttiva() Then
                Return 0
            End If
            stLampo = Not stLampo
            If GetFocus() = hWin Then
                InvalidateRect(hWin, NULL, FALSE)
            End If
            Return 0
        Case WM_LBUTTONDOWN
            SetFocus(hWin)
            If hWin <> StAreaAttiva() Then
                Return 0
            End If
            Dim l As Long
            Dim c As Long
            StPuntoCella(CShort(LOWORD(lParam)), CShort(HIWORD(lParam)), l, c)
            stSelL1 = l
            stSelC1 = c
            stSelL2 = l
            stSelC2 = c
            stSelAttiva = False
            stTrascina = True
            SetCapture(hWin)
            InvalidateRect(hWin, NULL, FALSE)
            Return 0
        Case WM_MOUSEMOVE
            If stTrascina Then
                Dim l As Long
                Dim c As Long
                StPuntoCella(CShort(LOWORD(lParam)), CShort(HIWORD(lParam)), l, c)
                If l <> stSelL2 OrElse c <> stSelC2 Then
                    stSelL2 = l
                    stSelC2 = c
                    stSelAttiva = CBool(stSelL1 <> stSelL2 OrElse stSelC1 <> stSelC2)
                    InvalidateRect(hWin, NULL, FALSE)
                End If
            End If
            Return 0
        Case WM_LBUTTONUP
            If stTrascina Then
                stTrascina = False
                ReleaseCapture()
            End If
            Return 0
        Case WM_RBUTTONUP
            If stSelAttiva Then
                StCopia()
            Else
                StIncolla()
            End If
            Return 0
        Case WM_MOUSEWHEEL
            If SimRotellaAltrove(hWin, wParam, lParam) Then
                Return 0
            End If
            Dim passi As Long = CShort(HIWORD(wParam)) \ 40
            stVista += passi
            If stVista > stStoriaN Then
                stVista = stStoriaN
            End If
            If stVista < 0 Then
                stVista = 0
            End If
            InvalidateRect(hWin, NULL, FALSE)
            Return 0
        Case WM_KEYDOWN
            Dim ctrl As Boolean = CBool((GetKeyState(VK_CONTROL) And &h8000) <> 0)
            Dim esc As String = Chr(27) & "["
            Select Case wParam
                Case VK_UP
                    StManda(esc & "A")
                Case VK_DOWN
                    StManda(esc & "B")
                Case VK_RIGHT
                    StManda(esc & "C")
                Case VK_LEFT
                    StManda(esc & "D")
                Case VK_HOME
                    StManda(esc & "H")
                Case VK_END
                    StManda(esc & "F")
                Case VK_DELETE
                    StManda(esc & "3~")
                Case VK_INSERT
                    StManda(esc & "2~")
                Case VK_PRIOR
                    If (GetKeyState(VK_SHIFT) And &h8000) <> 0 Then
                        stVista += stRig - 1
                        If stVista > stStoriaN Then
                            stVista = stStoriaN
                        End If
                        InvalidateRect(hWin, NULL, FALSE)
                    Else
                        StManda(esc & "5~")
                    End If
                Case VK_NEXT
                    If (GetKeyState(VK_SHIFT) And &h8000) <> 0 Then
                        stVista -= stRig - 1
                        If stVista < 0 Then
                            stVista = 0
                        End If
                        InvalidateRect(hWin, NULL, FALSE)
                    Else
                        StManda(esc & "6~")
                    End If
                Case VK_F1 To VK_F4
                    StManda(Chr(27) & "O" & Chr(Asc("P") + wParam - VK_F1))
                Case Asc("C")
                    If ctrl AndAlso stSelAttiva Then
                        StCopia()
                        stSelAttiva = False
                        InvalidateRect(hWin, NULL, FALSE)
                        Return 0
                    End If
                    Return DefWindowProc(hWin, msg, wParam, lParam)
                Case Asc("V")
                    If ctrl Then
                        StIncolla()
                        Return 0
                    End If
                    Return DefWindowProc(hWin, msg, wParam, lParam)
                Case Else
                    Return DefWindowProc(hWin, msg, wParam, lParam)
            End Select
            Return 0
        Case WM_CHAR
            Dim ch As Long = wParam
            If ch = 22 Then
                Return 0
            End If
            If ch = 3 AndAlso stSelAttiva Then
                Return 0
            End If
            If stSelAttiva Then
                stSelAttiva = False
                InvalidateRect(hWin, NULL, FALSE)
            End If
            If ch = 13 Then
                StManda(IIf(stInvio = 0, Chr(13), IIf(stInvio = 1, Chr(10), Chr(13, 10))))
            ElseIf ch < 256 Then
                StManda(Chr(ch))
            End If
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub StRegistra()
    Static fatta As Boolean
    If fatta Then
        Exit Sub
    End If
    fatta = True
    StMisuraCarattere()
    Dim wc As WNDCLASSEX
    wc.cbSize = SizeOf(WNDCLASSEX)
    wc.style = CS_DBLCLKS
    wc.lpfnWndProc = @WndProcSt
    wc.hInstance = hIst
    wc.hCursor = LoadCursor(NULL, IDC_IBEAM)
    wc.lpszClassName = @stClasse
    RegisterClassEx(@wc)
    Dim wf As WNDCLASSEX
    wf.cbSize = SizeOf(WNDCLASSEX)
    wf.lpfnWndProc = @WndProcStFin
    wf.hInstance = hIst
    wf.hCursor = LoadCursor(NULL, IDC_ARROW)
    wf.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
    wf.lpszClassName = @stClasseFin
    RegisterClassEx(@wf)
End Sub

Function WndProcStFin(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_SIZE
            If hStFinArea <> NULL Then
                MoveWindow(hStFinArea, 0, 0, LOWORD(lParam), HIWORD(lParam), TRUE)
            End If
            Return 0
        Case WM_SETFOCUS
            If hStFinArea <> NULL Then
                SetFocus(hStFinArea)
            End If
            Return 0
        Case WM_CLOSE
            DestroyWindow(hWin)
            Return 0
        Case WM_DESTROY
            KillTimer(hStFinArea, 1)
            hStFinArea = NULL
            hStFin = NULL
            If hStPannello <> NULL Then
                Dim rc As RECT
                GetClientRect(hStPannello, @rc)
                StRidimensiona((rc.right - 8) \ stCw, (rc.bottom - 8) \ stCh)
                InvalidateRect(hStPannello, NULL, FALSE)
                SetFocus(hStPannello)
            End If
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub StApriFinestra()
    If hStFin <> NULL Then
        SetForegroundWindow(hStFin)
        Exit Sub
    End If
    StRegistra()
    Dim stile As DWORD = WS_OVERLAPPED Or WS_CAPTION Or WS_SYSMENU Or WS_MINIMIZEBOX
    Dim rc As RECT
    rc.right = 100 * stCw + 8
    rc.bottom = 32 * stCh + 8
    AdjustWindowRectEx(@rc, stile, FALSE, 0)
    Dim titolo As String = TX("st.titolo", "Terminale del simulatore")
    hStFin = CreateWindowEx(0, @stClasseFin, StrPtr(titolo), stile, CW_USEDEFAULT, CW_USEDEFAULT, rc.right - rc.left, rc.bottom - rc.top, hSim, NULL, hIst, NULL)
    If hStFin = NULL Then
        Exit Sub
    End If
    hStFinArea = CreateWindowEx(0, @stClasse, NULL, WS_CHILD Or WS_VISIBLE, 0, 0, 100 * stCw + 8, 32 * stCh + 8, hStFin, Cast(HMENU, Cast(INT_PTR, IDC_ST_AREA)), hIst, NULL)
    SetTimer(hStFinArea, 1, 500, NULL)
    StRidimensiona(100, 32)
    ShowWindow(hStFin, SW_SHOW)
    SetFocus(hStFinArea)
    StAggiorna()
End Sub

Sub StCreaControlli(ByVal genitore As HWND)
    StRegistra()
    stModo = IIf(LeggiIni("SimTerminale", "modo") = "raw", 0, 1)
    stInvio = ValInt(LeggiIni("SimTerminale", "invio"))
    If stInvio < 0 OrElse stInvio > 2 Then
        stInvio = 0
    End If
    stEco = CBool(LeggiIni("SimTerminale", "eco") = "1")
    CreaControllo("BUTTON", "RAW", BS_AUTORADIOBUTTON Or BS_PUSHLIKE Or WS_GROUP, 0, 0, 10, 10, IDC_ST_RAW)
    CreaControllo("BUTTON", "VT100", BS_AUTORADIOBUTTON Or BS_PUSHLIKE, 0, 0, 10, 10, IDC_ST_VT)
    CheckRadioButton(genitore, IDC_ST_RAW, IDC_ST_VT, IIf(stModo = 0, IDC_ST_RAW, IDC_ST_VT))
    CreaControllo("STATIC", TX("st.invio", "Invio:"), SS_LEFT, 0, 0, 10, 10, IDC_ST_LBLINVIO)
    Dim hc As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 0, 0, 10, 10, IDC_ST_INVIO)
    Dim voci(0 To 2) As String = {"CR", "LF", "CR+LF"}
    For k As Long = 0 To 2
        SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(voci(k))))
    Next
    SendMessage(hc, CB_SETCURSEL, stInvio, 0)
    CreaControllo("BUTTON", TX("st.eco", "Eco locale"), BS_AUTOCHECKBOX Or WS_TABSTOP, 0, 0, 10, 10, IDC_ST_ECO)
    If stEco Then
        CheckDlgButton(genitore, IDC_ST_ECO, BST_CHECKED)
    End If
    CreaControllo("BUTTON", TX("sim.pulisci", "Pulisci"), BS_PUSHBUTTON Or WS_TABSTOP, 0, 0, 10, 10, IDC_ST_PULISCI)
    CreaControllo("BUTTON", TX("st.finestra", "Apri in una finestra"), BS_PUSHBUTTON Or WS_TABSTOP, 0, 0, 10, 10, IDC_ST_FINESTRA)
    hStPannello = CreateWindowEx(WS_EX_CLIENTEDGE, @stClasse, NULL, WS_CHILD, 0, 0, 10, 10, genitore, Cast(HMENU, Cast(INT_PTR, IDC_ST_AREA)), hIst, NULL)
    SetTimer(hStPannello, 1, 500, NULL)
    StPulisci()
End Sub

Sub StDisponi(ByVal xR As Long, ByVal yC As Long, ByVal fondo As Long)
    Dim y As Long = yC + 30
    MoveWindow(GetDlgItem(hSim, IDC_ST_RAW), xR, y, 56, 24, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_ST_VT), xR + 58, y, 62, 24, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_ST_LBLINVIO), xR + 130, y + 4, 44, 20, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_ST_INVIO), xR + 176, y, 80, 200, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_ST_ECO), xR + 262, y + 2, 82, 22, TRUE)
    y += 28
    MoveWindow(GetDlgItem(hSim, IDC_ST_PULISCI), xR, y, 100, 24, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_ST_FINESTRA), xR + 106, y, 238, 24, TRUE)
    y += 30
    MoveWindow(hStPannello, xR, y, 344, fondo - y, TRUE)
End Sub

Sub StMostra(ByVal mostra As Boolean)
    Dim s As Long = IIf(mostra, SW_SHOW, SW_HIDE)
    For id As Long = IDC_ST_RAW To IDC_ST_LBLINVIO
        If id <> IDC_ST_AREA Then
            ShowWindow(GetDlgItem(hSim, id), s)
        End If
    Next
    ShowWindow(hStPannello, s)
End Sub

Function StComando(ByVal id As Long, ByVal notifica As Long) As Boolean
    Select Case id
        Case IDC_ST_RAW, IDC_ST_VT
            stModo = IIf(id = IDC_ST_RAW, 0, 1)
            stStato = 0
            ScriviIni("SimTerminale", "modo", IIf(stModo = 0, "raw", "vt100"))
            SetFocus(StAreaAttiva())
        Case IDC_ST_INVIO
            If notifica = CBN_SELCHANGE Then
                stInvio = SendMessage(GetDlgItem(hSim, IDC_ST_INVIO), CB_GETCURSEL, 0, 0)
                ScriviIni("SimTerminale", "invio", Str(stInvio))
                SetFocus(StAreaAttiva())
            End If
        Case IDC_ST_ECO
            stEco = CBool(IsDlgButtonChecked(hSim, IDC_ST_ECO) = BST_CHECKED)
            ScriviIni("SimTerminale", "eco", IIf(stEco, "1", "0"))
            SetFocus(StAreaAttiva())
        Case IDC_ST_PULISCI
            StPulisci()
            StAggiorna()
            SetFocus(StAreaAttiva())
        Case IDC_ST_FINESTRA
            StApriFinestra()
        Case Else
            Return False
    End Select
    Return True
End Function

Sub StChiudi()
    If hStFin <> NULL Then
        DestroyWindow(hStFin)
    End If
    If hStPannello <> NULL Then
        KillTimer(hStPannello, 1)
    End If
    hStPannello = NULL
End Sub

Dim Shared stGancio As HHOOK

Function RatioCbt(ByVal codice As Long, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    If codice = HCBT_DESTROYWND Then
        Dim h As HWND = Cast(HWND, wParam)
        If (GetWindowLongPtr(h, GWL_STYLE) And WS_CHILD) = 0 AndAlso (GetActiveWindow() = h OrElse GetForegroundWindow() = h) Then
            Dim prop As HWND = GetWindow(h, GW_OWNER)
            If prop <> NULL AndAlso IsWindowVisible(prop) <> 0 Then
                If IsWindowEnabled(prop) = 0 Then
                    EnableWindow(prop, TRUE)
                End If
                SetActiveWindow(prop)
                If hFinestra <> NULL Then
                    PostMessage(hFinestra, WM_RATIO_RIATTIVA, 0, Cast(LPARAM, prop))
                End If
            End If
        End If
    End If
    Return CallNextHookEx(stGancio, codice, wParam, lParam)
End Function

Sub RatioAttivaGancio()
    If stGancio = NULL Then
        stGancio = SetWindowsHookEx(WH_CBT, @RatioCbt, NULL, GetCurrentThreadId())
    End If
End Sub

Function SimRotellaAltrove(ByVal hWin As HWND, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As Boolean
    If hSim = NULL Then
        Return False
    End If
    Dim pt As POINT
    pt.x = CShort(LOWORD(lParam))
    pt.y = CShort(HIWORD(lParam))
    Dim h As HWND = WindowFromPoint(pt)
    If h = NULL OrElse h = hWin Then
        Return False
    End If
    If h <> hSimSchema AndAlso h <> hSimOnde AndAlso h <> hSdTab AndAlso h <> hStPannello AndAlso h <> hSimReg AndAlso h <> hSimMem Then
        Return False
    End If
    SendMessage(h, WM_MOUSEWHEEL, wParam, lParam)
    Return True
End Function
