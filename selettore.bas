
Function SelMax(ByVal a As Long, ByVal b As Long) As Long
    Return IIf(a > b, a, b)
End Function

Const SJ_NULLO = 0
Const SJ_BOOL = 1
Const SJ_NUM = 2
Const SJ_TESTO = 3
Const SJ_LISTA = 4
Const SJ_OGGETTO = 5

Type SelSJNodo
    tipo As Long
    num As Double
    s As String
    chiave As String
    figlio As Long
    ultimo As Long
    fratello As Long
End Type

Dim Shared sjN() As SelSJNodo
Dim Shared sjConta As Long
Dim Shared sjTesto As String
Dim Shared sjPos As Long
Dim Shared sjErrore As String

Sub SJAzzera()
    ReDim sjN(0 To 4095)
    sjConta = 0
End Sub

Function SJNuovo(ByVal tipo As Long) As Long
    If sjConta > UBound(sjN) Then
        ReDim Preserve sjN(0 To UBound(sjN) * 2 + 1)
    End If
    Dim i As Long = sjConta
    sjN(i).tipo = tipo
    sjN(i).num = 0
    sjN(i).s = ""
    sjN(i).chiave = ""
    sjN(i).figlio = -1
    sjN(i).ultimo = -1
    sjN(i).fratello = -1
    sjConta += 1
    Return i
End Function

Sub SJAggiungiFiglio(ByVal padre As Long, ByVal f As Long)
    If sjN(padre).figlio < 0 Then
        sjN(padre).figlio = f
    Else
        sjN(sjN(padre).ultimo).fratello = f
    End If
    sjN(padre).ultimo = f
End Sub

Sub SJSaltaSpazi()
    Do While sjPos <= Len(sjTesto)
        Dim c As UByte = sjTesto[sjPos - 1]
        If c = 32 OrElse c = 9 OrElse c = 10 OrElse c = 13 Then
            sjPos += 1
        Else
            Exit Do
        End If
    Loop
End Sub

Function SJUtf8(ByVal u As ULong) As String
    If u < &h80 Then
        Return Chr(u)
    ElseIf u < &h800 Then
        Return Chr(&hC0 Or (u Shr 6), &h80 Or (u And &h3F))
    ElseIf u < &h10000 Then
        Return Chr(&hE0 Or (u Shr 12), &h80 Or ((u Shr 6) And &h3F), &h80 Or (u And &h3F))
    End If
    Return Chr(&hF0 Or (u Shr 18), &h80 Or ((u Shr 12) And &h3F), &h80 Or ((u Shr 6) And &h3F), &h80 Or (u And &h3F))
End Function

Function SJLeggiTesto() As String
    Dim r As String
    sjPos += 1
    Dim inizio As Long = sjPos
    Do While sjPos <= Len(sjTesto)
        Dim c As UByte = sjTesto[sjPos - 1]
        If c = 34 Then
            r &= Mid(sjTesto, inizio, sjPos - inizio)
            sjPos += 1
            Return Utf8ToAnsi(r)
        ElseIf c = 92 Then
            r &= Mid(sjTesto, inizio, sjPos - inizio)
            Dim e As String = Mid(sjTesto, sjPos + 1, 1)
            Select Case e
                Case "n"
                    r &= Chr(13, 10)
                Case "t"
                    r &= Chr(9)
                Case "r"
                Case "b", "f"
                Case "u"
                    Dim u As ULong = ValUInt("&H" & Mid(sjTesto, sjPos + 2, 4))
                    sjPos += 4
                    If u >= &hD800 AndAlso u <= &hDBFF AndAlso Mid(sjTesto, sjPos + 2, 2) = "\u" Then
                        Dim u2 As ULong = ValUInt("&H" & Mid(sjTesto, sjPos + 4, 4))
                        u = &h10000 + ((u - &hD800) Shl 10) + (u2 - &hDC00)
                        sjPos += 6
                    End If
                    r &= SJUtf8(u)
                Case Else
                    r &= e
            End Select
            sjPos += 2
            inizio = sjPos
        Else
            sjPos += 1
        End If
    Loop
    sjErrore = "testo non chiuso"
    Return Utf8ToAnsi(r)
End Function

Declare Function SJLeggiValore() As Long

Function SJLeggiValore() As Long
    SJSaltaSpazi()
    If sjPos > Len(sjTesto) Then
        sjErrore = "fine inattesa"
        Return SJNuovo(SJ_NULLO)
    End If
    Dim c As String = Mid(sjTesto, sjPos, 1)
    Select Case c
        Case "{"
            Dim o As Long = SJNuovo(SJ_OGGETTO)
            sjPos += 1
            SJSaltaSpazi()
            If Mid(sjTesto, sjPos, 1) = "}" Then
                sjPos += 1
                Return o
            End If
            Do
                SJSaltaSpazi()
                If Mid(sjTesto, sjPos, 1) <> """" Then
                    sjErrore = "chiave attesa alla posizione " & sjPos
                    Return o
                End If
                Dim k As String = SJLeggiTesto()
                SJSaltaSpazi()
                If Mid(sjTesto, sjPos, 1) <> ":" Then
                    sjErrore = "':' atteso alla posizione " & sjPos
                    Return o
                End If
                sjPos += 1
                Dim v As Long = SJLeggiValore()
                sjN(v).chiave = k
                SJAggiungiFiglio(o, v)
                SJSaltaSpazi()
                Dim s As String = Mid(sjTesto, sjPos, 1)
                sjPos += 1
                If s = "}" Then
                    Return o
                ElseIf s <> "," Then
                    sjErrore = "',' o '}' atteso alla posizione " & (sjPos - 1)
                    Return o
                End If
            Loop
        Case "["
            Dim l As Long = SJNuovo(SJ_LISTA)
            sjPos += 1
            SJSaltaSpazi()
            If Mid(sjTesto, sjPos, 1) = "]" Then
                sjPos += 1
                Return l
            End If
            Do
                Dim v As Long = SJLeggiValore()
                SJAggiungiFiglio(l, v)
                SJSaltaSpazi()
                Dim s As String = Mid(sjTesto, sjPos, 1)
                sjPos += 1
                If s = "]" Then
                    Return l
                ElseIf s <> "," Then
                    sjErrore = "',' o ']' atteso alla posizione " & (sjPos - 1)
                    Return l
                End If
            Loop
        Case """"
            Dim t As Long = SJNuovo(SJ_TESTO)
            sjN(t).s = SJLeggiTesto()
            Return t
        Case "t"
            sjPos += 4
            Dim b As Long = SJNuovo(SJ_BOOL)
            sjN(b).num = 1
            Return b
        Case "f"
            sjPos += 5
            Return SJNuovo(SJ_BOOL)
        Case "n"
            sjPos += 4
            Return SJNuovo(SJ_NULLO)
    End Select
    Dim inizio As Long = sjPos
    Do While sjPos <= Len(sjTesto) AndAlso InStr("+-0123456789.eE", Mid(sjTesto, sjPos, 1)) > 0
        sjPos += 1
    Loop
    If sjPos = inizio Then
        sjErrore = "valore non valido alla posizione " & sjPos
        sjPos += 1
        Return SJNuovo(SJ_NULLO)
    End If
    Dim nn As Long = SJNuovo(SJ_NUM)
    sjN(nn).num = Val(Mid(sjTesto, inizio, sjPos - inizio))
    Return nn
End Function

Function SJLeggiFile(ByRef percorso As String, ByRef errore As String) As Long
    errore = ""
    Dim s As String
    If LeggiFileBinario(percorso, s) = False Then
        errore = TX("sel.json_manca", "File non leggibile:") & " " & percorso
        Return -1
    End If
    If Left(s, 3) = Chr(&hEF, &hBB, &hBF) Then
        s = Mid(s, 4)
    End If
    sjTesto = s
    sjPos = 1
    sjErrore = ""
    Dim r As Long = SJLeggiValore()
    sjTesto = ""
    If sjErrore <> "" Then
        errore = percorso & ": " & sjErrore
        Return -1
    End If
    Return r
End Function

Function SJTrova(ByVal o As Long, ByRef chiave As String) As Long
    If o < 0 Then
        Return -1
    End If
    If sjN(o).tipo <> SJ_OGGETTO Then
        Return -1
    End If
    Dim f As Long = sjN(o).figlio
    Do While f >= 0
        If sjN(f).chiave = chiave Then
            Return f
        End If
        f = sjN(f).fratello
    Loop
    Return -1
End Function

Function SJComeTesto(ByVal n As Long) As String
    If n < 0 Then
        Return ""
    End If
    Select Case sjN(n).tipo
        Case SJ_TESTO
            Return sjN(n).s
        Case SJ_NUM
            Dim v As Double = sjN(n).num
            If v = Int(v) AndAlso Abs(v) < 1e15 Then
                Return LTrim(Str(CLngInt(v)))
            End If
            Return LTrim(Str(v))
        Case SJ_BOOL
            Return IIf(sjN(n).num <> 0, "si", "no")
        Case SJ_LISTA
            Dim r As String
            Dim f As Long = sjN(n).figlio
            Do While f >= 0
                If r <> "" Then
                    r &= ", "
                End If
                r &= SJComeTesto(f)
                f = sjN(f).fratello
            Loop
            Return r
    End Select
    Return ""
End Function

Function SJTestoDi(ByVal o As Long, ByRef chiave As String) As String
    Return SJComeTesto(SJTrova(o, chiave))
End Function

Function SJNumDi(ByVal o As Long, ByRef chiave As String, ByRef presente As Boolean) As Double
    Dim n As Long = SJTrova(o, chiave)
    presente = False
    If n < 0 Then
        Return 0
    End If
    If sjN(n).tipo = SJ_NUM Then
        presente = True
        Return sjN(n).num
    ElseIf sjN(n).tipo = SJ_TESTO AndAlso sjN(n).s <> "" Then
        presente = True
        Return Val(sjN(n).s)
    End If
    Return 0
End Function

Function SJBoolDi(ByVal o As Long, ByRef chiave As String) As Boolean
    Dim n As Long = SJTrova(o, chiave)
    If n < 0 Then
        Return False
    End If
    If sjN(n).tipo = SJ_BOOL OrElse sjN(n).tipo = SJ_NUM Then
        Return CBool(sjN(n).num <> 0)
    End If
    Return CBool(LCase(sjN(n).s) = "si" OrElse LCase(sjN(n).s) = "true")
End Function

Function SJListaTesti(ByVal n As Long, v() As String) As Long
    Dim c As Long = 0
    If n < 0 Then
        Return 0
    End If
    If sjN(n).tipo = SJ_TESTO Then
        If sjN(n).s = "" Then
            Return 0
        End If
        ReDim v(0 To 0)
        v(0) = sjN(n).s
        Return 1
    End If
    If sjN(n).tipo <> SJ_LISTA Then
        Return 0
    End If
    Dim f As Long = sjN(n).figlio
    Do While f >= 0
        ReDim Preserve v(0 To c)
        v(c) = SJComeTesto(f)
        c += 1
        f = sjN(f).fratello
    Loop
    Return c
End Function

Function SJTestoJson(ByRef s As String) As String
    Dim u As String = AnsiToUtf8(s)
    Dim r As String = """"
    For i As Long = 0 To Len(u) - 1
        Dim c As UByte = u[i]
        Select Case c
            Case 34
                r &= "\"""
            Case 92
                r &= "\\"
            Case 13
            Case 10
                r &= "\n"
            Case 9
                r &= "\t"
            Case Is < 32
            Case Else
                r &= Chr(c)
        End Select
    Next
    Return r & """"
End Function

Function SJNumeroJson(ByVal v As Double) As String
    If v = Int(v) AndAlso Abs(v) < 1e15 Then
        Return LTrim(Str(CLngInt(v)))
    End If
    Return LTrim(Str(v))
End Function

Declare Function SJScrivi(ByVal n As Long, ByVal rientro As Long) As String

Function SJScrivi(ByVal n As Long, ByVal rientro As Long) As String
    Dim sp As String = Space(rientro * 2)
    Dim sp2 As String = Space(rientro * 2 + 2)
    Select Case sjN(n).tipo
        Case SJ_NULLO
            Return "null"
        Case SJ_BOOL
            Return IIf(sjN(n).num <> 0, "true", "false")
        Case SJ_NUM
            Return SJNumeroJson(sjN(n).num)
        Case SJ_TESTO
            Return SJTestoJson(sjN(n).s)
        Case SJ_LISTA
            If sjN(n).figlio < 0 Then
                Return "[]"
            End If
            Dim semplice As Boolean = True
            Dim f As Long = sjN(n).figlio
            Do While f >= 0
                If sjN(f).tipo = SJ_LISTA OrElse sjN(f).tipo = SJ_OGGETTO Then
                    semplice = False
                End If
                f = sjN(f).fratello
            Loop
            Dim r As String = "["
            f = sjN(n).figlio
            Do While f >= 0
                If semplice Then
                    r &= SJScrivi(f, rientro + 1)
                Else
                    r &= Chr(13, 10) & sp2 & SJScrivi(f, rientro + 1)
                End If
                f = sjN(f).fratello
                If f >= 0 Then
                    r &= IIf(semplice, ", ", ",")
                End If
            Loop
            If semplice Then
                Return r & "]"
            End If
            Return r & Chr(13, 10) & sp & "]"
        Case SJ_OGGETTO
            If sjN(n).figlio < 0 Then
                Return "{}"
            End If
            Dim r As String = "{"
            Dim f As Long = sjN(n).figlio
            Do While f >= 0
                r &= Chr(13, 10) & sp2 & SJTestoJson(sjN(f).chiave) & ": " & SJScrivi(f, rientro + 1)
                f = sjN(f).fratello
                If f >= 0 Then
                    r &= ","
                End If
            Loop
            Return r & Chr(13, 10) & sp & "}"
    End Select
    Return "null"
End Function

Function SJImposta(ByVal o As Long, ByRef chiave As String, ByVal tipo As Long) As Long
    Dim n As Long = SJTrova(o, chiave)
    If n >= 0 Then
        sjN(n).tipo = tipo
        sjN(n).s = ""
        sjN(n).num = 0
        sjN(n).figlio = -1
        sjN(n).ultimo = -1
        Return n
    End If
    n = SJNuovo(tipo)
    sjN(n).chiave = chiave
    SJAggiungiFiglio(o, n)
    Return n
End Function

Sub SJTogli(ByVal o As Long, ByRef chiave As String)
    Dim prec As Long = -1
    Dim f As Long = sjN(o).figlio
    Do While f >= 0
        If sjN(f).chiave = chiave Then
            If prec < 0 Then
                sjN(o).figlio = sjN(f).fratello
            Else
                sjN(prec).fratello = sjN(f).fratello
            End If
            If sjN(o).ultimo = f Then
                sjN(o).ultimo = prec
            End If
            Exit Sub
        End If
        prec = f
        f = sjN(f).fratello
    Loop
End Sub

Sub SJImpostaTesto(ByVal o As Long, ByRef chiave As String, ByRef valore As String)
    If valore = "" Then
        SJTogli(o, chiave)
        Exit Sub
    End If
    Dim n As Long = SJImposta(o, chiave, SJ_TESTO)
    sjN(n).s = valore
End Sub

Sub SJImpostaNumero(ByVal o As Long, ByRef chiave As String, ByRef valore As String)
    Dim t As String = Trim(SostituisciTesto(valore, ",", "."))
    If t = "" Then
        SJTogli(o, chiave)
        Exit Sub
    End If
    Dim n As Long = SJImposta(o, chiave, SJ_NUM)
    sjN(n).num = Val(t)
End Sub

Sub SJImpostaBool(ByVal o As Long, ByRef chiave As String, ByVal valore As Boolean)
    Dim n As Long = SJImposta(o, chiave, SJ_BOOL)
    sjN(n).num = IIf(valore, 1, 0)
End Sub

Dim Shared selCaricato As Boolean
Dim Shared selErrori As String

Dim Shared selCN As Long
Dim Shared selCChiave() As String
Dim Shared selCTipo() As String
Dim Shared selCDove() As String
Dim Shared selCGruppo() As String
Dim Shared selCFiltro() As String
Dim Shared selCEt() As String
Dim Shared selCUnita() As String
Dim Shared selCValori() As String
Dim Shared selCPadre() As Long
Dim Shared selCNomeFile() As String
Dim Shared selCRighe() As Long

Dim Shared selGrN As Long
Dim Shared selGrId() As String
Dim Shared selGrEt() As String

Dim Shared selMN As Long
Dim Shared selMId() As String
Dim Shared selMNodo() As Long
Dim Shared selMCartella() As String
Dim Shared selMUtente() As Boolean

Dim Shared selSN As Long
Dim Shared selSId() As String
Dim Shared selSNodo() As Long
Dim Shared selSMicro() As Long
Dim Shared selSCartella() As String
Dim Shared selSBase() As String
Dim Shared selSUtente() As Boolean

Dim Shared selNonSpec As String

Function SelInglese() As Boolean
    If percorsoLingua = "" Then
        Return False
    End If
    Return CBool(InStr(LCase(percorsoLingua), "\it.ini") = 0)
End Function

Function SelEtichetta(ByVal o As Long) As String
    Dim t As String
    If SelInglese() Then
        t = SJTestoDi(o, "en")
    End If
    If t = "" Then
        t = SJTestoDi(o, "it")
    End If
    Return t
End Function

Function SelCartellaBase() As String
    Dim agg As String = CartellaDati() & "\schede_db_base"
    If FileExists(agg & "\campi.json") <> 0 Then
        Return agg
    End If
    Return ExePath() & "\schede_db"
End Function

Function SelCartellaUtente() As String
    Return CartellaDati() & "\schede_db_utente"
End Function

Sub SelCreaCartella(ByRef c As String)
    If CartellaEsiste(c) Then
        Exit Sub
    End If
    Dim p As Long = InStrRev(c, "\")
    If p > 3 Then
        SelCreaCartella(Left(c, p - 1))
    End If
    MkDir(c)
End Sub

Function SelSottocartelle(ByRef cartella As String, nomi() As String) As Long
    Dim n As Long = 0
    Dim fd As WIN32_FIND_DATA
    Dim schema As String = cartella & "\*"
    Dim h As HANDLE = FindFirstFile(StrPtr(schema), @fd)
    If h = INVALID_HANDLE_VALUE Then
        Return 0
    End If
    Do
        Dim nome As String = fd.cFileName
        If (fd.dwFileAttributes And FILE_ATTRIBUTE_DIRECTORY) <> 0 AndAlso nome <> "." AndAlso nome <> ".." Then
            ReDim Preserve nomi(0 To n)
            nomi(n) = nome
            n += 1
        End If
    Loop While FindNextFile(h, @fd) <> 0
    FindClose(h)
    For i As Long = 1 To n - 1
        Dim t As String = nomi(i)
        Dim j As Long = i - 1
        Do While j >= 0 AndAlso LCase(nomi(j)) > LCase(t)
            nomi(j + 1) = nomi(j)
            j -= 1
        Loop
        nomi(j + 1) = t
    Next
    Return n
End Function

Sub SelAggiungiCampo(ByVal o As Long, ByVal padre As Long)
    Dim chiave As String = SJTestoDi(o, "chiave")
    If chiave = "" Then
        Exit Sub
    End If
    Dim i As Long = -1
    For k As Long = 0 To selCN - 1
        If selCChiave(k) = chiave Then
            i = k
            Exit For
        End If
    Next
    If i < 0 Then
        i = selCN
        selCN += 1
        ReDim Preserve selCChiave(0 To i)
        ReDim Preserve selCTipo(0 To i)
        ReDim Preserve selCDove(0 To i)
        ReDim Preserve selCGruppo(0 To i)
        ReDim Preserve selCFiltro(0 To i)
        ReDim Preserve selCEt(0 To i)
        ReDim Preserve selCUnita(0 To i)
        ReDim Preserve selCValori(0 To i)
        ReDim Preserve selCPadre(0 To i)
        ReDim Preserve selCNomeFile(0 To i)
        ReDim Preserve selCRighe(0 To i)
    End If
    selCChiave(i) = chiave
    selCTipo(i) = SJTestoDi(o, "tipo")
    selCDove(i) = SJTestoDi(o, "dove")
    If padre >= 0 Then
        selCDove(i) = selCDove(padre)
        selCGruppo(i) = selCGruppo(padre)
    Else
        selCGruppo(i) = SJTestoDi(o, "gruppo")
    End If
    selCFiltro(i) = SJTestoDi(o, "filtro")
    selCEt(i) = SelEtichetta(o)
    If selCEt(i) = "" Then
        selCEt(i) = chiave
    End If
    selCUnita(i) = SJTestoDi(o, "unita")
    selCPadre(i) = padre
    selCNomeFile(i) = SJTestoDi(o, "nome_file")
    Dim pr As Boolean
    selCRighe(i) = CLng(SJNumDi(o, "righe", pr))
    Dim v() As String
    Dim nv As Long = SJListaTesti(SJTrova(o, "valori"), v())
    If nv = 0 Then
        nv = SJListaTesti(SJTrova(o, "tipi"), v())
    End If
    selCValori(i) = ""
    For k As Long = 0 To nv - 1
        selCValori(i) &= IIf(k > 0, Chr(1), "") & v(k)
    Next
    Dim d As Long = SJTrova(o, "dettagli")
    If d >= 0 Then
        Dim f As Long = sjN(d).figlio
        Do While f >= 0
            SelAggiungiCampo(f, i)
            f = sjN(f).fratello
        Loop
    End If
End Sub

Sub SelLeggiCampi(ByRef percorso As String, ByVal anche_gruppi As Boolean)
    Dim errore As String
    Dim r As Long = SJLeggiFile(percorso, errore)
    If r < 0 Then
        If errore <> "" AndAlso FileExists(percorso) <> 0 Then
            selErrori &= errore & NL()
        End If
        Exit Sub
    End If
    If anche_gruppi Then
        Dim ns As Long = SJTrova(r, "non_specificato")
        If ns >= 0 Then
            selNonSpec = SelEtichetta(ns)
        End If
        Dim g As Long = SJTrova(r, "gruppi")
        If g >= 0 Then
            Dim f As Long = sjN(g).figlio
            Do While f >= 0
                ReDim Preserve selGrId(0 To selGrN)
                ReDim Preserve selGrEt(0 To selGrN)
                selGrId(selGrN) = SJTestoDi(f, "id")
                selGrEt(selGrN) = SelEtichetta(f)
                selGrN += 1
                f = sjN(f).fratello
            Loop
        End If
    End If
    Dim lc As Long = SJTrova(r, "campi")
    If lc >= 0 Then
        Dim f As Long = sjN(lc).figlio
        Do While f >= 0
            SelAggiungiCampo(f, -1)
            f = sjN(f).fratello
        Loop
    End If
End Sub

Function SelTrovaMicro(ByRef id As String) As Long
    For i As Long = 0 To selMN - 1
        If LCase(selMId(i)) = LCase(id) Then
            Return i
        End If
    Next
    Return -1
End Function

Function SelTrovaScheda(ByRef id As String) As Long
    For i As Long = 0 To selSN - 1
        If LCase(selSId(i)) = LCase(id) Then
            Return i
        End If
    Next
    Return -1
End Function

Sub SelLeggiMicro(ByRef cartella As String, ByVal utente As Boolean)
    Dim nomi() As String
    Dim n As Long = SelSottocartelle(cartella & "\micro", nomi())
    For k As Long = 0 To n - 1
        Dim c As String = cartella & "\micro\" & nomi(k)
        Dim errore As String
        Dim r As Long = SJLeggiFile(c & "\dati.json", errore)
        If r < 0 Then
            If errore <> "" Then
                selErrori &= errore & NL()
            End If
            Continue For
        End If
        Dim i As Long = SelTrovaMicro(nomi(k))
        If i < 0 Then
            i = selMN
            selMN += 1
            ReDim Preserve selMId(0 To i)
            ReDim Preserve selMNodo(0 To i)
            ReDim Preserve selMCartella(0 To i)
            ReDim Preserve selMUtente(0 To i)
        End If
        selMId(i) = nomi(k)
        selMNodo(i) = r
        selMCartella(i) = c
        selMUtente(i) = utente
    Next
End Sub

Sub SelLeggiSchede(ByRef cartella As String, ByVal utente As Boolean)
    Dim nomi() As String
    Dim n As Long = SelSottocartelle(cartella & "\schede", nomi())
    For k As Long = 0 To n - 1
        Dim c As String = cartella & "\schede\" & nomi(k)
        Dim errore As String
        Dim r As Long = SJLeggiFile(c & "\dati.json", errore)
        If r < 0 Then
            If errore <> "" Then
                selErrori &= errore & NL()
            End If
            Continue For
        End If
        Dim i As Long = SelTrovaScheda(nomi(k))
        If i < 0 Then
            i = selSN
            selSN += 1
            ReDim Preserve selSId(0 To i)
            ReDim Preserve selSNodo(0 To i)
            ReDim Preserve selSMicro(0 To i)
            ReDim Preserve selSCartella(0 To i)
            ReDim Preserve selSBase(0 To i)
            ReDim Preserve selSUtente(0 To i)
            selSBase(i) = c
        End If
        selSId(i) = nomi(k)
        selSNodo(i) = r
        selSCartella(i) = c
        selSUtente(i) = utente
    Next
End Sub

Sub SelCaricaDatabase()
    SJAzzera()
    selErrori = ""
    selCN = 0
    selGrN = 0
    selMN = 0
    selSN = 0
    selNonSpec = TX("sel.non_specificato", "non specificato dal costruttore")
    Dim cartBase As String = SelCartellaBase()
    Dim ut As String = SelCartellaUtente()
    SelLeggiCampi(cartBase & "\campi.json", True)
    SelLeggiCampi(ut & "\campi_utente.json", False)
    SelLeggiMicro(cartBase, False)
    SelLeggiMicro(ut, True)
    SelLeggiSchede(cartBase, False)
    SelLeggiSchede(ut, True)
    For i As Long = 0 To selSN - 1
        selSMicro(i) = SelTrovaMicro(SJTestoDi(selSNodo(i), "micro"))
    Next
    selCaricato = True
End Sub

Function SelTrovaCampo(ByRef chiave As String) As Long
    For i As Long = 0 To selCN - 1
        If selCChiave(i) = chiave Then
            Return i
        End If
    Next
    Return -1
End Function

Function SelValoriCampo(ByVal c As Long, v() As String) As Long
    If selCValori(c) = "" Then
        Return 0
    End If
    Return DividiCampi(selCValori(c), Chr(1), v())
End Function

Function SelNodo(ByVal b As Long, ByRef chiave As String) As Long
    Dim n As Long = SJTrova(selSNodo(b), chiave)
    If n >= 0 Then
        Return n
    End If
    If selSMicro(b) >= 0 Then
        Return SJTrova(selMNodo(selSMicro(b)), chiave)
    End If
    Return -1
End Function

Function SelTesto(ByVal b As Long, ByRef chiave As String) As String
    Return SJComeTesto(SelNodo(b, chiave))
End Function

Function SelNumero(ByVal b As Long, ByRef chiave As String, ByRef presente As Boolean) As Double
    Dim n As Long = SJTrova(selSNodo(b), chiave)
    If n >= 0 Then
        Return SJNumDi(selSNodo(b), chiave, presente)
    End If
    If selSMicro(b) >= 0 Then
        Return SJNumDi(selMNodo(selSMicro(b)), chiave, presente)
    End If
    presente = False
    Return 0
End Function

Function SelVero(ByVal b As Long, ByRef chiave As String) As Boolean
    If SJTrova(selSNodo(b), chiave) >= 0 Then
        Return SJBoolDi(selSNodo(b), chiave)
    End If
    If selSMicro(b) >= 0 Then
        Return SJBoolDi(selMNodo(selSMicro(b)), chiave)
    End If
    Return False
End Function

Function SelLista(ByVal b As Long, ByVal c As Long, v() As String) As Long
    Dim n As Long = SJListaTesti(SJTrova(selSNodo(b), selCChiave(c)), v())
    If selSMicro(b) >= 0 AndAlso (n = 0 OrElse selCDove(c) = "entrambi") Then
        Dim w() As String
        Dim nw As Long = SJListaTesti(SJTrova(selMNodo(selSMicro(b)), selCChiave(c)), w())
        For k As Long = 0 To nw - 1
            Dim c2 As Boolean = False
            For j As Long = 0 To n - 1
                If v(j) = w(k) Then
                    c2 = True
                End If
            Next
            If c2 = False Then
                ReDim Preserve v(0 To n)
                v(n) = w(k)
                n += 1
            End If
        Next
    End If
    Return n
End Function

Function SelFileScheda(ByVal b As Long, ByRef chiave As String) As String
    Dim nome As String = SJTestoDi(selSNodo(b), chiave)
    If nome = "" Then
        Return ""
    End If
    If FileExists(selSCartella(b) & "\" & nome) <> 0 Then
        Return selSCartella(b) & "\" & nome
    End If
    If FileExists(selSBase(b) & "\" & nome) <> 0 Then
        Return selSBase(b) & "\" & nome
    End If
    Return ""
End Function

Function SelNomeScheda(ByVal b As Long) As String
    Dim t As String = SJTestoDi(selSNodo(b), "nome")
    If t = "" Then
        t = selSId(b)
    End If
    Return t
End Function

Function SelNomeMicro(ByVal b As Long) As String
    If selSMicro(b) < 0 Then
        Return SJTestoDi(selSNodo(b), "micro")
    End If
    Dim t As String = SJTestoDi(selMNodo(selSMicro(b)), "nome")
    If t = "" Then
        t = selMId(selSMicro(b))
    End If
    Return t
End Function

Function SelNumeroTesto(ByVal v As Double, ByRef unita As String) As String
    Dim t As String = SJNumeroJson(v)
    If SelInglese() = False Then
        t = SostituisciTesto(t, ".", ",")
    End If
    If unita <> "" Then
        t &= " " & unita
    End If
    Return t
End Function

Function SelTestoCampo(ByVal b As Long, ByVal c As Long) As String
    Select Case selCTipo(c)
        Case "checkbox"
            Dim n As Long = SelNodo(b, selCChiave(c))
            If n < 0 Then
                Return ""
            End If
            Return IIf(SelVero(b, selCChiave(c)), TX("sel.si", "si"), TX("sel.no", "no"))
        Case "numero"
            Dim pr As Boolean
            Dim v As Double = SelNumero(b, selCChiave(c), pr)
            If pr = False Then
                Return ""
            End If
            Return SelNumeroTesto(v, selCUnita(c))
        Case "multi"
            Dim v() As String
            Dim n As Long = SelLista(b, c, v())
            Dim r As String
            For k As Long = 0 To n - 1
                r &= IIf(k > 0, ", ", "") & v(k)
            Next
            Return r
        Case "convertitori"
            Dim l As Long = SelNodo(b, selCChiave(c))
            If l < 0 Then
                Return ""
            End If
            If sjN(l).tipo <> SJ_LISTA OrElse sjN(l).figlio < 0 Then
                Return TX("sel.nessuno", "nessuno")
            End If
            Dim r As String
            Dim f As Long = sjN(l).figlio
            Do While f >= 0
                Dim parte As String
                Dim pr As Boolean
                Dim k As Double = SJNumDi(f, "canali", pr)
                If pr Then
                    parte = SJNumeroJson(k) & "x "
                End If
                k = SJNumDi(f, "bit", pr)
                If pr Then
                    parte &= SJNumeroJson(k) & " bit"
                End If
                Dim tipoC As String = SJTestoDi(f, "tipo")
                If tipoC <> "" Then
                    parte &= " " & tipoC
                End If
                k = SJNumDi(f, "ksps", pr)
                If pr Then
                    parte &= ", " & SelNumeroTesto(k, "kSPS")
                End If
                r &= IIf(r <> "", "; ", "") & Trim(parte)
                f = sjN(f).fratello
            Loop
            Return r
        Case "file"
            Return ""
    End Select
    Return SelTesto(b, selCChiave(c))
End Function

Type SelGdipIngresso
    versione As ULong
    richiamo As Any Ptr
    senzaFilo As Long
    senzaCodec As Long
End Type

Type TSelGdipAvvia As Function stdcall (ByVal gettone As ULONG_PTR Ptr, ByVal ingresso As Any Ptr, ByVal uscita As Any Ptr) As Long
Type TSelGdipDaFile As Function stdcall (ByVal nome As Any Ptr, ByVal immagine As Any Ptr Ptr) As Long
Type TSelGdipHbitmap As Function stdcall (ByVal immagine As Any Ptr, ByVal hbm As HBITMAP Ptr, ByVal sfondo As ULong) As Long
Type TSelGdipLibera As Function stdcall (ByVal immagine As Any Ptr) As Long

Dim Shared selGdipProvato As Boolean
Dim Shared selGdipDaFile As TSelGdipDaFile
Dim Shared selGdipHbitmap As TSelGdipHbitmap
Dim Shared selGdipLibera As TSelGdipLibera

Sub SelAvviaGdip()
    If selGdipProvato Then
        Exit Sub
    End If
    selGdipProvato = True
    Dim libreria As HMODULE = LoadLibrary("gdiplus.dll")
    If libreria = NULL Then
        Exit Sub
    End If
    Dim avvia As TSelGdipAvvia = Cast(TSelGdipAvvia, GetProcAddress(libreria, "GdiplusStartup"))
    selGdipDaFile = Cast(TSelGdipDaFile, GetProcAddress(libreria, "GdipCreateBitmapFromFile"))
    selGdipHbitmap = Cast(TSelGdipHbitmap, GetProcAddress(libreria, "GdipCreateHBITMAPFromBitmap"))
    selGdipLibera = Cast(TSelGdipLibera, GetProcAddress(libreria, "GdipDisposeImage"))
    If avvia = 0 OrElse selGdipDaFile = 0 OrElse selGdipHbitmap = 0 OrElse selGdipLibera = 0 Then
        selGdipDaFile = 0
        Exit Sub
    End If
    Dim ingresso As SelGdipIngresso
    ingresso.versione = 1
    Dim gettone As ULONG_PTR
    If avvia(@gettone, @ingresso, NULL) <> 0 Then
        selGdipDaFile = 0
    End If
End Sub

Function SelCaricaBitmap(ByRef percorso As String) As HBITMAP
    If percorso = "" OrElse FileExists(percorso) = 0 Then
        Return NULL
    End If
    SelAvviaGdip()
    If selGdipDaFile <> 0 Then
        Dim n As Long = MultiByteToWideChar(CP_ACP, 0, StrPtr(percorso), -1, NULL, 0)
        Dim w As UShort Ptr = Allocate((n + 1) * 2)
        MultiByteToWideChar(CP_ACP, 0, StrPtr(percorso), -1, Cast(LPWSTR, w), n)
        Dim img As Any Ptr
        Dim hbm As HBITMAP = NULL
        If selGdipDaFile(w, @img) = 0 Then
            selGdipHbitmap(img, @hbm, &hFFFFFFFF)
            selGdipLibera(img)
        End If
        Deallocate(w)
        If hbm <> NULL Then
            Return hbm
        End If
    End If
    Return Cast(HBITMAP, LoadImage(NULL, StrPtr(percorso), IMAGE_BITMAP, 0, 0, LR_LOADFROMFILE Or LR_CREATEDIBSECTION))
End Function

Sub SelDimensioni(ByVal hbm As HBITMAP, ByRef w As Long, ByRef h As Long)
    Dim bm As BITMAP
    w = 0
    h = 0
    If hbm <> NULL AndAlso GetObject(hbm, SizeOf(BITMAP), @bm) <> 0 Then
        w = bm.bmWidth
        h = Abs(bm.bmHeight)
    End If
End Sub

Function SelRiduci(ByVal sorgente As HBITMAP, ByVal maxW As Long, ByVal maxH As Long) As HBITMAP
    Dim sw As Long
    Dim sh As Long
    SelDimensioni(sorgente, sw, sh)
    If sw <= 0 OrElse sh <= 0 Then
        Return NULL
    End If
    Dim dw As Long = maxW
    Dim dh As Long = CLng(CDbl(sh) * maxW / sw)
    If dh > maxH Then
        dh = maxH
        dw = CLng(CDbl(sw) * maxH / sh)
    End If
    If dw < 1 Then
        dw = 1
    End If
    If dh < 1 Then
        dh = 1
    End If
    Dim schermo As HDC = GetDC(NULL)
    Dim dcS As HDC = CreateCompatibleDC(schermo)
    Dim dcD As HDC = CreateCompatibleDC(schermo)
    Dim hbm As HBITMAP = CreateCompatibleBitmap(schermo, dw, dh)
    Dim vS As HGDIOBJ = SelectObject(dcS, sorgente)
    Dim vD As HGDIOBJ = SelectObject(dcD, hbm)
    SetStretchBltMode(dcD, HALFTONE)
    SetBrushOrgEx(dcD, 0, 0, NULL)
    StretchBlt(dcD, 0, 0, dw, dh, dcS, 0, 0, sw, sh, SRCCOPY)
    SelectObject(dcS, vS)
    SelectObject(dcD, vD)
    DeleteDC(dcS)
    DeleteDC(dcD)
    ReleaseDC(NULL, schermo)
    Return hbm
End Function

Function SelCaricaRidotta(ByRef percorso As String, ByVal maxW As Long, ByVal maxH As Long) As HBITMAP
    Dim grande As HBITMAP = SelCaricaBitmap(percorso)
    If grande = NULL Then
        Return NULL
    End If
    Dim r As HBITMAP = SelRiduci(grande, maxW, maxH)
    DeleteObject(grande)
    Return r
End Function

Sub SelDisegnaCentrata(ByVal dc As HDC, ByVal hbm As HBITMAP, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long)
    Dim bw As Long
    Dim bh As Long
    SelDimensioni(hbm, bw, bh)
    If bw <= 0 Then
        Exit Sub
    End If
    Dim dcM As HDC = CreateCompatibleDC(dc)
    Dim v As HGDIOBJ = SelectObject(dcM, hbm)
    BitBlt(dc, x + (w - bw) \ 2, y + (h - bh) \ 2, bw, bh, dcM, 0, 0, SRCCOPY)
    SelectObject(dcM, v)
    DeleteDC(dcM)
End Sub

Function SelPixelRgb(ByVal sorgente As HBITMAP, ByVal w As Long, ByVal h As Long) As String
    Dim bi As BITMAPINFO
    bi.bmiHeader.biSize = SizeOf(BITMAPINFOHEADER)
    bi.bmiHeader.biWidth = w
    bi.bmiHeader.biHeight = -h
    bi.bmiHeader.biPlanes = 1
    bi.bmiHeader.biBitCount = 32
    bi.bmiHeader.biCompression = BI_RGB
    Dim pixel As UByte Ptr
    Dim schermo As HDC = GetDC(NULL)
    Dim dib As HBITMAP = CreateDIBSection(schermo, @bi, DIB_RGB_COLORS, Cast(Any Ptr Ptr, @pixel), NULL, 0)
    If dib = NULL OrElse pixel = 0 Then
        ReleaseDC(NULL, schermo)
        Return ""
    End If
    Dim sw As Long
    Dim sh As Long
    SelDimensioni(sorgente, sw, sh)
    Dim dcS As HDC = CreateCompatibleDC(schermo)
    Dim dcD As HDC = CreateCompatibleDC(schermo)
    Dim vS As HGDIOBJ = SelectObject(dcS, sorgente)
    Dim vD As HGDIOBJ = SelectObject(dcD, dib)
    SetStretchBltMode(dcD, HALFTONE)
    SetBrushOrgEx(dcD, 0, 0, NULL)
    StretchBlt(dcD, 0, 0, w, h, dcS, 0, 0, sw, sh, SRCCOPY)
    GdiFlush()
    Dim r As String = Space(w * h * 3)
    Dim k As Long = 0
    For i As Long = 0 To w * h - 1
        r[k] = pixel[i * 4 + 2]
        r[k + 1] = pixel[i * 4 + 1]
        r[k + 2] = pixel[i * 4]
        k += 3
    Next
    SelectObject(dcS, vS)
    SelectObject(dcD, vD)
    DeleteDC(dcS)
    DeleteDC(dcD)
    DeleteObject(dib)
    ReleaseDC(NULL, schermo)
    Return r
End Function

Const R_ET = 0
Const R_CHECK = 1
Const R_MIN = 2
Const R_COMBO = 3
Const R_COMBOMIN = 4
Const R_CASELLA = 5
Const R_CONV_CANALI = 6
Const R_CONV_BIT = 7
Const R_CONV_KSPS = 8
Const R_CONV_TIPO = 9
Const R_UNITA = 10

Type SelRiga
    campo As Long
    gruppo As Long
    padre As Long
    n As Long
    h(0 To 4) As HWND
    x(0 To 4) As Long
    w(0 To 4) As Long
    ruolo(0 To 4) As Long
    valore(0 To 4) As String
    attivo(0 To 4) As Boolean
    numero(0 To 4) As Double
    scelta(0 To 4) As Long
End Type

Dim Shared selR() As SelRiga
Dim Shared selRN As Long
Dim Shared selIdFiltro As Long
Dim Shared selGruppoF() As Long
Dim Shared selGruppoFN As Long
Dim Shared selGruppoVisto As Long
Dim Shared selYFiltri As Long

Dim Shared hSel As HWND
Dim Shared hSelGriglia As HWND
Dim Shared hSelDett As HWND
Dim Shared selVis() As Long
Dim Shared selVisN As Long
Dim Shared selScrollY As Long
Dim Shared selTrascina As Boolean
Dim Shared selTrascinaY0 As Long
Dim Shared selScrollY0 As Long
Dim Shared selScelta As Long
Dim Shared selStoria() As Long
Dim Shared selStoriaN As Long
Dim Shared selStoriaPos As Long
Dim Shared selMini() As HBITMAP
Dim Shared selMiniFatta() As Boolean
Dim Shared selVista As Long
Dim Shared selGrande As HBITMAP
Dim Shared selGrandeChiave As String
Dim Shared selTabPagina As Long
Dim Shared selTabPagine As Long
Dim Shared selPerProgetto As Boolean
Dim Shared selModo As Long
Dim Shared selModoRichiesto As Long
Dim Shared selUsa As Boolean
Dim Shared selEsito As Boolean
Dim Shared selRisTipo As String
Dim Shared selRisCodice As String
Dim Shared selRisScheda As Long
Dim Shared selTipiCod() As String
Dim Shared selTipiN As Long
Dim Shared selFontTitolo As HFONT
Dim Shared selFontPiccolo As HFONT
Dim Shared selFontGrassetto As HFONT
Dim Shared selClassiFatte As Boolean
Dim Shared selClasseFin As ZString * 32 = "RatioSelettore"
Dim Shared selClasseGriglia As ZString * 32 = "RatioSelGriglia"
Dim Shared selClasseDett As ZString * 32 = "RatioSelDettaglio"
Dim Shared selClasseEditor As ZString * 32 = "RatioSelEditor"
Dim Shared selClasseCampo As ZString * 32 = "RatioSelNuovoCampo"
Dim Shared selClassePuls As ZString * 32 = "RatioSelPulsante"
Dim Shared selClasseRecenti As ZString * 32 = "RatioInizioRecenti"
Dim Shared selRecN As Long
Dim Shared selRecPercorso() As String
Dim Shared selRecNome() As String
Dim Shared selRecCartella() As String
Dim Shared selRecEtichetta() As String
Dim Shared selRecImg() As HBITMAP
Dim Shared selRecSel As Long
Dim Shared selRecSopra As Long = -1
Declare Function WndProcSelRecenti(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT

Function SelNuovaRiga(ByVal campo As Long, ByVal padre As Long) As Long
    ReDim Preserve selR(0 To selRN)
    Dim i As Long = selRN
    selR(i).campo = campo
    selR(i).padre = padre
    selR(i).n = 0
    selR(i).gruppo = -1
    For k As Long = 0 To selGrN - 1
        If selGrId(k) = selCGruppo(campo) Then
            selR(i).gruppo = k
        End If
    Next
    selRN += 1
    Return i
End Function

Sub SelControllo(ByVal r As Long, ByVal ruolo As Long, ByRef classe As String, ByRef testo As String, _
                 ByVal stile As DWORD, ByVal x As Long, ByVal w As Long, ByRef valore As String = "", ByVal stileEx As DWORD = 0)
    Dim k As Long = selR(r).n
    selR(r).h(k) = CreaControllo(classe, testo, stile, x, 0, w, IIf(classe = "COMBOBOX", 640, 22), IDC_SEL_FILTRO0 + selIdFiltro, stileEx)
    ShowWindow(selR(r).h(k), SW_HIDE)
    selIdFiltro += 1
    selR(r).x(k) = x
    selR(r).w(k) = w
    selR(r).ruolo(k) = ruolo
    selR(r).valore(k) = valore
    selR(r).n = k + 1
End Sub

Declare Function SelContiene(v() As String, ByVal n As Long, ByRef cercato As String) As Boolean

Function SelValoreUsato(ByVal c As Long, ByRef valore As String) As Boolean
    Dim ca As Long = SelTrovaCampo(selCChiave(c) & "_alt")
    For b As Long = 0 To selSN - 1
        If LCase(SelTesto(b, selCChiave(c))) = LCase(valore) Then
            Return True
        End If
        If ca >= 0 Then
            Dim va() As String
            Dim na As Long = SelLista(b, ca, va())
            If SelContiene(va(), na, valore) Then
                Return True
            End If
        End If
    Next
    Return False
End Function

Sub SelRiempiCombo(ByVal h As HWND, ByVal c As Long, ByRef primo As String, ByVal conNonSpec As Boolean)
    SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(primo)))
    Dim v() As String
    Dim n As Long = SelValoriCampo(c, v())
    Dim voci As Long = 1
    For k As Long = 0 To n - 1
        If selCTipo(c) <> "elenco" OrElse SelValoreUsato(c, v(k)) Then
            SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(v(k))))
            voci += 1
        End If
    Next
    If conNonSpec Then
        SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(selNonSpec)))
        voci += 1
    End If
    SendMessage(h, CB_SETMINVISIBLE, voci, 0)
    SendMessage(h, CB_SETCURSEL, 0, 0)
End Sub

Sub SelRigheCaselle(ByVal c As Long, ByVal padre As Long, ByVal x0 As Long)
    Dim v() As String
    Dim n As Long = SelValoriCampo(c, v())
    Dim r As Long = -1
    For k As Long = 0 To n - 1
        If k Mod 2 = 0 Then
            r = SelNuovaRiga(c, padre)
        End If
        Dim x As Long = IIf(k Mod 2 = 0, x0, x0 + (SEL_SW - x0) \ 2 + 4)
        SelControllo(r, R_CASELLA, "BUTTON", v(k), BS_AUTOCHECKBOX Or WS_TABSTOP, x, (SEL_SW - x0) \ 2 - 6, v(k))
    Next
End Sub

Sub SelRigaMinimo(ByVal c As Long, ByVal padre As Long, ByVal x0 As Long, ByRef etichetta As String, ByVal ruolo As Long, ByRef unita As String)
    Dim r As Long = SelNuovaRiga(c, padre)
    SelControllo(r, R_ET, "STATIC", etichetta, SS_LEFT Or SS_NOPREFIX, x0, 168 - (x0 - SEL_SX))
    SelControllo(r, R_ET, "STATIC", TX("sel.almeno", "almeno"), SS_LEFT, SEL_SX + 172, 48)
    SelControllo(r, ruolo, "EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, SEL_SX + 222, 54, "", WS_EX_CLIENTEDGE)
    If unita <> "" Then
        SelControllo(r, R_UNITA, "STATIC", unita, SS_LEFT Or SS_NOPREFIX, SEL_SX + 282, 40)
    End If
End Sub

Sub SelCreaFiltri()
    selRN = 0
    selIdFiltro = 0
    Erase selR
    Dim xD As Long = SEL_SX + 22
    For c As Long = 0 To selCN - 1
        If selCPadre(c) >= 0 OrElse selCFiltro(c) = "" OrElse selCFiltro(c) = "nessuno" Then
            Continue For
        End If
        Select Case selCTipo(c)
            Case "checkbox"
                Dim r As Long = SelNuovaRiga(c, -1)
                SelControllo(r, R_CHECK, "BUTTON", selCEt(c), BS_AUTOCHECKBOX Or WS_TABSTOP, SEL_SX, SEL_SW - 10)
                For d As Long = 0 To selCN - 1
                    If selCPadre(d) <> c Then
                        Continue For
                    End If
                    If selCTipo(d) = "elenco" Then
                        Dim rd As Long = SelNuovaRiga(d, c)
                        SelControllo(rd, R_ET, "STATIC", selCEt(d) & " " & TX("sel.almeno", "almeno"), SS_LEFT Or SS_NOPREFIX, xD, 130)
                        SelControllo(rd, R_COMBOMIN, "COMBOBOX", "", CBS_DROPDOWNLIST Or WS_VSCROLL Or WS_TABSTOP, xD + 132, SEL_SW - 132 - (xD - SEL_SX))
                        SelRiempiCombo(selR(rd).h(1), d, TX("sel.qualsiasi", "Qualsiasi"), False)
                    ElseIf selCTipo(d) = "multi" Then
                        Dim re As Long = SelNuovaRiga(d, c)
                        SelControllo(re, R_ET, "STATIC", selCEt(d) & ":", SS_LEFT Or SS_NOPREFIX, xD, SEL_SW - 30)
                        SelRigheCaselle(d, c, xD)
                    End If
                Next
            Case "numero"
                SelRigaMinimo(c, -1, SEL_SX, selCEt(c), R_MIN, selCUnita(c))
            Case "elenco"
                Dim r As Long = SelNuovaRiga(c, -1)
                SelControllo(r, R_ET, "STATIC", selCEt(c) & ":", SS_LEFT Or SS_NOPREFIX, SEL_SX, 130)
                SelControllo(r, R_COMBO, "COMBOBOX", "", CBS_DROPDOWNLIST Or WS_VSCROLL Or WS_TABSTOP, SEL_SX + 132, SEL_SW - 132)
                SelRiempiCombo(selR(r).h(1), c, TX("sel.tutti", "Tutti"), False)
            Case "multi"
                Dim r As Long = SelNuovaRiga(c, -1)
                SelControllo(r, R_ET, "STATIC", selCEt(c) & ":", SS_LEFT Or SS_NOPREFIX, SEL_SX, SEL_SW - 10)
                SelRigheCaselle(c, -1, SEL_SX + 8)
            Case "convertitori"
                Dim r As Long = SelNuovaRiga(c, -1)
                SelControllo(r, R_CHECK, "BUTTON", selCEt(c), BS_AUTOCHECKBOX Or WS_TABSTOP, SEL_SX, SEL_SW - 10)
                SelRigaMinimo(c, c, xD, TX("sel.canali", "Canali"), R_CONV_CANALI, "")
                SelRigaMinimo(c, c, xD, TX("sel.risoluzione", "Risoluzione"), R_CONV_BIT, "bit")
                SelRigaMinimo(c, c, xD, TX("sel.velocita", "Velocità"), R_CONV_KSPS, "kSPS")
                Dim rt As Long = SelNuovaRiga(c, c)
                SelControllo(rt, R_ET, "STATIC", TX("sel.tipo_conv", "Tipo:"), SS_LEFT, xD, 130)
                SelControllo(rt, R_CONV_TIPO, "COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, xD + 132, SEL_SW - 132 - (xD - SEL_SX))
                SelRiempiCombo(selR(rt).h(1), c, TX("sel.qualsiasi", "Qualsiasi"), True)
        End Select
    Next
    selGruppoFN = 0
    Erase selGruppoF
    For g As Long = 0 To selGrN - 1
        For r As Long = 0 To selRN - 1
            If selR(r).gruppo = g Then
                ReDim Preserve selGruppoF(0 To selGruppoFN)
                selGruppoF(selGruppoFN) = g
                selGruppoFN += 1
                Exit For
            End If
        Next
    Next
End Sub

Dim Shared selRNascosta() As Boolean
Dim Shared selEscludiCampo As Long = -1

Function SelPadreAttivo(ByVal padre As Long) As Boolean
    If padre < 0 Then
        Return True
    End If
    For r As Long = 0 To selRN - 1
        If selR(r).campo = padre AndAlso selR(r).padre < 0 Then
            For k As Long = 0 To selR(r).n - 1
                If selR(r).ruolo(k) = R_CHECK Then
                    Return CBool(SendMessage(selR(r).h(k), BM_GETCHECK, 0, 0) = BST_CHECKED)
                End If
            Next
        End If
    Next
    Return True
End Function

Sub SelDisponiFiltri()
    Dim g As Long = -1
    If selGruppoVisto >= 0 AndAlso selGruppoVisto < selGruppoFN Then
        g = selGruppoF(selGruppoVisto)
    End If
    Dim y As Long = selYFiltri
    For r As Long = 0 To selRN - 1
        Dim vis As Boolean = CBool(selR(r).gruppo = g) AndAlso SelPadreAttivo(selR(r).padre)
        If r <= UBound(selRNascosta) AndAlso vis Then
            vis = Not selRNascosta(r)
        End If
        For k As Long = 0 To selR(r).n - 1
            If vis Then
                Dim alto As Long = IIf(selR(r).ruolo(k) = R_COMBO OrElse selR(r).ruolo(k) = R_COMBOMIN OrElse selR(r).ruolo(k) = R_CONV_TIPO, 640, 22)
                Dim dy As Long = IIf(selR(r).ruolo(k) = R_ET OrElse selR(r).ruolo(k) = R_UNITA, 3, 0)
                MoveWindow(selR(r).h(k), selR(r).x(k), y + dy, selR(r).w(k), alto, TRUE)
                ShowWindow(selR(r).h(k), SW_SHOW)
            Else
                ShowWindow(selR(r).h(k), SW_HIDE)
            End If
        Next
        If vis Then
            y += 27
        End If
    Next
End Sub

Sub SelLeggiStatoFiltri()
    For r As Long = 0 To selRN - 1
        For k As Long = 0 To selR(r).n - 1
            selR(r).attivo(k) = False
            Select Case selR(r).ruolo(k)
                Case R_CHECK, R_CASELLA
                    selR(r).attivo(k) = CBool(SendMessage(selR(r).h(k), BM_GETCHECK, 0, 0) = BST_CHECKED)
                Case R_MIN, R_CONV_CANALI, R_CONV_BIT, R_CONV_KSPS
                    Dim n As Long = GetWindowTextLength(selR(r).h(k))
                    Dim t As String = Space(n + 1)
                    GetWindowText(selR(r).h(k), StrPtr(t), n + 1)
                    t = Trim(SostituisciTesto(Left(t, n), ",", "."))
                    If t <> "" Then
                        selR(r).attivo(k) = True
                        selR(r).numero(k) = Val(t)
                    End If
                Case R_COMBO, R_COMBOMIN, R_CONV_TIPO
                    Dim s As Long = SendMessage(selR(r).h(k), CB_GETCURSEL, 0, 0)
                    selR(r).scelta(k) = s
                    If s > 0 Then
                        selR(r).attivo(k) = True
                        Dim lt As Long = SendMessage(selR(r).h(k), CB_GETLBTEXTLEN, s, 0)
                        Dim t As String = Space(lt + 1)
                        SendMessage(selR(r).h(k), CB_GETLBTEXT, s, Cast(LPARAM, StrPtr(t)))
                        selR(r).valore(k) = Left(t, lt)
                    End If
            End Select
        Next
    Next
End Sub

Function SelContiene(v() As String, ByVal n As Long, ByRef cercato As String) As Boolean
    For k As Long = 0 To n - 1
        If LCase(v(k)) = LCase(cercato) Then
            Return True
        End If
    Next
    Return False
End Function

Function SelConvOk(ByVal b As Long, ByVal c As Long) As Boolean
    Dim l As Long = SelNodo(b, selCChiave(c))
    If l < 0 OrElse sjN(l).tipo <> SJ_LISTA Then
        Return False
    End If
    Dim f As Long = sjN(l).figlio
    Do While f >= 0
        Dim ok As Boolean = True
        For r As Long = 0 To selRN - 1
            If selR(r).campo <> c OrElse selR(r).padre <> c Then
                Continue For
            End If
            For k As Long = 0 To selR(r).n - 1
                If selR(r).attivo(k) = False Then
                    Continue For
                End If
                Dim pr As Boolean
                Select Case selR(r).ruolo(k)
                    Case R_CONV_CANALI
                        If SJNumDi(f, "canali", pr) < selR(r).numero(k) OrElse pr = False Then
                            ok = False
                        End If
                    Case R_CONV_BIT
                        If SJNumDi(f, "bit", pr) < selR(r).numero(k) OrElse pr = False Then
                            ok = False
                        End If
                    Case R_CONV_KSPS
                        If SJNumDi(f, "ksps", pr) < selR(r).numero(k) OrElse pr = False Then
                            ok = False
                        End If
                    Case R_CONV_TIPO
                        If LCase(SJTestoDi(f, "tipo")) <> LCase(selR(r).valore(k)) Then
                            ok = False
                        End If
                End Select
            Next
        Next
        If ok Then
            Return True
        End If
        f = sjN(f).fratello
    Loop
    Return False
End Function

Function SelTestoCercato() As String
    Dim h As HWND = GetDlgItem(hSel, IDC_SEL_CERCA)
    Dim n As Long = GetWindowTextLength(h)
    Dim t As String = Space(n + 1)
    GetWindowText(h, StrPtr(t), n + 1)
    Return LCase(Trim(Left(t, n)))
End Function

Function SelCorrisponde(ByVal b As Long, ByRef cercato As String) As Boolean
    If cercato <> "" Then
        Dim t As String = LCase(SelNomeScheda(b) & " " & SJTestoDi(selSNodo(b), "codice") & " " & SelNomeMicro(b) & " " & _
                                SJTestoDi(selSNodo(b), "produttore") & " " & SJTestoDi(selSNodo(b), "fqbn") & " " & selSId(b))
        If selSMicro(b) >= 0 Then
            t &= " " & LCase(SJTestoDi(selMNodo(selSMicro(b)), "famiglia") & " " & SJTestoDi(selMNodo(selSMicro(b)), "core"))
        End If
        Dim paroleT() As String
        Dim np As Long = DividiCampi(cercato, " ", paroleT())
        For k As Long = 0 To np - 1
            If paroleT(k) <> "" AndAlso InStr(t, paroleT(k)) = 0 Then
                Return False
            End If
        Next
    End If
    For r As Long = 0 To selRN - 1
        If selR(r).padre >= 0 AndAlso SelPadreAttivo(selR(r).padre) = False Then
            Continue For
        End If
        Dim c As Long = selR(r).campo
        If selEscludiCampo >= 0 AndAlso (c = selEscludiCampo OrElse selR(r).padre = selEscludiCampo) Then
            Continue For
        End If
        For k As Long = 0 To selR(r).n - 1
            If selR(r).attivo(k) = False Then
                Continue For
            End If
            Select Case selR(r).ruolo(k)
                Case R_CHECK
                    If selCTipo(c) = "convertitori" Then
                        If SelConvOk(b, c) = False Then
                            Return False
                        End If
                    ElseIf SelVero(b, selCChiave(c)) = False Then
                        Return False
                    End If
                Case R_MIN
                    Dim pr As Boolean
                    Dim v As Double = SelNumero(b, selCChiave(c), pr)
                    If pr = False OrElse v < selR(r).numero(k) Then
                        Return False
                    End If
                Case R_COMBO
                    If selCTipo(c) = "multi" Then
                        Dim v() As String
                        Dim n As Long = SelLista(b, c, v())
                        If SelContiene(v(), n, selR(r).valore(k)) = False Then
                            Return False
                        End If
                    ElseIf LCase(SelTesto(b, selCChiave(c))) <> LCase(selR(r).valore(k)) Then
                        Dim ca As Long = SelTrovaCampo(selCChiave(c) & "_alt")
                        If ca < 0 Then
                            Return False
                        End If
                        Dim va() As String
                        Dim na As Long = SelLista(b, ca, va())
                        If SelContiene(va(), na, selR(r).valore(k)) = False Then
                            Return False
                        End If
                    End If
                Case R_COMBOMIN
                    Dim v() As String
                    Dim n As Long = SelValoriCampo(c, v())
                    Dim valB As String = LCase(SelTesto(b, selCChiave(c)))
                    Dim posV As Long = -1
                    For q As Long = 0 To n - 1
                        If LCase(v(q)) = valB Then
                            posV = q + 1
                        End If
                    Next
                    If posV < selR(r).scelta(k) Then
                        Return False
                    End If
                Case R_CASELLA
                    Dim v() As String
                    Dim n As Long = SelLista(b, c, v())
                    If SelContiene(v(), n, selR(r).valore(k)) = False Then
                        Return False
                    End If
            End Select
        Next
    Next
    Return True
End Function

Function SelAttiviNelGruppo(ByVal g As Long) As Long
    Dim n As Long = 0
    For r As Long = 0 To selRN - 1
        If selR(r).gruppo <> g Then
            Continue For
        End If
        If selR(r).padre >= 0 AndAlso SelPadreAttivo(selR(r).padre) = False Then
            Continue For
        End If
        For k As Long = 0 To selR(r).n - 1
            If selR(r).attivo(k) Then
                n += 1
            End If
        Next
    Next
    Return n
End Function

Sub SelAggiornaGruppi()
    Dim h As HWND = GetDlgItem(hSel, IDC_SEL_GRUPPI)
    Dim scelto As Long = SendMessage(h, LB_GETCURSEL, 0, 0)
    SendMessage(h, WM_SETREDRAW, FALSE, 0)
    SendMessage(h, LB_RESETCONTENT, 0, 0)
    For i As Long = 0 To selGruppoFN - 1
        Dim n As Long = SelAttiviNelGruppo(selGruppoF(i))
        Dim t As String = selGrEt(selGruppoF(i))
        If n > 0 Then
            t &= "   (" & n & ")"
        End If
        SendMessage(h, LB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
    Next
    SendMessage(h, LB_SETCURSEL, IIf(scelto >= 0, scelto, selGruppoVisto), 0)
    SendMessage(h, WM_SETREDRAW, TRUE, 0)
    InvalidateRect(h, NULL, TRUE)
End Sub

Declare Sub SelMostraScheda(ByVal b As Long, ByVal inStoria As Boolean)
Declare Sub SelAggiornaScorrimento()

Function SelFirmaCampo(ByVal b As Long, ByVal c As Long) As String
    Select Case selCTipo(c)
        Case "checkbox"
            Return IIf(SelVero(b, selCChiave(c)), "1", "0")
        Case "numero"
            Dim pr As Boolean
            Dim v As Double = SelNumero(b, selCChiave(c), pr)
            If pr = False Then
                Return ""
            End If
            Return Str(v)
    End Select
    Return "#" & LCase(SelTestoCampo(b, c))
End Function

Sub SelAggiornaPertinenza(ByRef cercato As String)
    If selRN <= 0 Then
        Exit Sub
    End If
    ReDim selRNascosta(0 To selRN - 1)
    For r As Long = 0 To selRN - 1
        If selR(r).padre >= 0 Then
            Continue For
        End If
        Dim c As Long = selR(r).campo
        Dim primo As Boolean = True
        For q As Long = 0 To r - 1
            If selR(q).padre < 0 AndAlso selR(q).campo = c Then
                primo = False
                Exit For
            End If
        Next
        If primo = False Then
            Continue For
        End If
        Dim usato As Boolean = False
        For q As Long = 0 To selRN - 1
            If selR(q).campo = c OrElse selR(q).padre = c Then
                For k As Long = 0 To selR(q).n - 1
                    If selR(q).attivo(k) Then
                        usato = True
                    End If
                Next
            End If
        Next
        If usato Then
            Continue For
        End If
        selEscludiCampo = c
        Dim primaFirma As String = ""
        Dim trovata As Boolean = False
        Dim distingue As Boolean = False
        For b As Long = 0 To selSN - 1
            If SelCorrisponde(b, cercato) = False Then
                Continue For
            End If
            Dim fi As String = SelFirmaCampo(b, c)
            If fi = "" Then
                Continue For
            End If
            If trovata = False Then
                primaFirma = fi
                trovata = True
            ElseIf fi <> primaFirma Then
                distingue = True
                Exit For
            End If
        Next
        selEscludiCampo = -1
        If distingue = False Then
            For q As Long = 0 To selRN - 1
                If selR(q).campo = c OrElse selR(q).padre = c Then
                    selRNascosta(q) = True
                End If
            Next
        End If
    Next
End Sub

Sub SelApplicaFiltri()
    SelLeggiStatoFiltri()
    Dim cercato As String = SelTestoCercato()
    selVisN = 0
    Erase selVis
    For b As Long = 0 To selSN - 1
        If SelCorrisponde(b, cercato) Then
            ReDim Preserve selVis(0 To selVisN)
            selVis(selVisN) = b
            selVisN += 1
        End If
    Next
    For i As Long = 1 To selVisN - 1
        Dim t As Long = selVis(i)
        Dim nt As String = LCase(SelNomeScheda(t))
        Dim j As Long = i - 1
        Do While j >= 0 AndAlso LCase(SelNomeScheda(selVis(j))) > nt
            selVis(j + 1) = selVis(j)
            j -= 1
        Loop
        selVis(j + 1) = t
    Next
    selScrollY = 0
    Dim conto As String
    If selVisN = 1 Then
        conto = TX("sel.una_scheda", "1 scheda corrisponde ai filtri")
    Else
        conto = selVisN & " " & TX("sel.schede_trovate", "schede corrispondono ai filtri") & "  (" & TX("sel.su", "su") & " " & selSN & ")"
    End If
    SetWindowText(GetDlgItem(hSel, IDC_SEL_CONTO), StrPtr(conto))
    SelAggiornaPertinenza(cercato)
    SelDisponiFiltri()
    SelAggiornaGruppi()
    SelAggiornaScorrimento()
    If hSelDett <> NULL AndAlso selVisN > 0 Then
        Dim vista As Boolean = False
        For i As Long = 0 To selVisN - 1
            If selVis(i) = selScelta Then
                vista = True
                Exit For
            End If
        Next
        If vista = False Then
            SelMostraScheda(selVis(0), True)
        End If
    End If
End Sub

Sub SelAzzeraFiltri()
    For r As Long = 0 To selRN - 1
        For k As Long = 0 To selR(r).n - 1
            Select Case selR(r).ruolo(k)
                Case R_CHECK, R_CASELLA
                    SendMessage(selR(r).h(k), BM_SETCHECK, BST_UNCHECKED, 0)
                Case R_MIN, R_CONV_CANALI, R_CONV_BIT, R_CONV_KSPS
                    SetWindowText(selR(r).h(k), "")
                Case R_COMBO, R_COMBOMIN, R_CONV_TIPO
                    SendMessage(selR(r).h(k), CB_SETCURSEL, 0, 0)
            End Select
        Next
    Next
    SetWindowText(GetDlgItem(hSel, IDC_SEL_CERCA), "")
    SelDisponiFiltri()
    SelApplicaFiltri()
End Sub

Function SelRigaDiControllo(ByVal id As Long, ByRef k As Long) As Long
    If id < IDC_SEL_FILTRO0 OrElse id >= IDC_SEL_FILTRO0 + selIdFiltro Then
        Return -1
    End If
    Dim h As HWND = GetDlgItem(hSel, id)
    For r As Long = 0 To selRN - 1
        For q As Long = 0 To selR(r).n - 1
            If selR(r).h(q) = h Then
                k = q
                Return r
            End If
        Next
    Next
    Return -1
End Function

Function SelRigheTotali() As Long
    Return (selVisN + SEL_COLONNE - 1) \ SEL_COLONNE
End Function

Function SelScrollMassimo(ByVal alto As Long) As Long
    Dim m As Long = SelRigheTotali() * SEL_CELLA_H + 4 - alto
    Return IIf(m > 0, m, 0)
End Function

Sub SelBarraGeometria(ByVal alto As Long, ByRef yCur As Long, ByRef hCur As Long)
    Dim totale As Long = SelRigheTotali() * SEL_CELLA_H + 4
    Dim m As Long = SelScrollMassimo(alto)
    If m = 0 OrElse totale <= 0 Then
        yCur = 0
        hCur = alto
        Exit Sub
    End If
    hCur = CLng(CDbl(alto) * alto / totale)
    If hCur < 40 Then
        hCur = 40
    End If
    yCur = CLng(CDbl(alto - hCur) * selScrollY / m)
End Sub

Sub SelImpostaScroll(ByVal y As Long)
    Dim rc As RECT
    GetClientRect(hSelGriglia, @rc)
    Dim m As Long = SelScrollMassimo(rc.bottom)
    If y > m Then
        y = m
    End If
    If y < 0 Then
        y = 0
    End If
    If y <> selScrollY Then
        selScrollY = y
        InvalidateRect(hSelGriglia, NULL, FALSE)
    End If
End Sub

Function SelMiniatura(ByVal b As Long) As HBITMAP
    If b > UBound(selMini) Then
        ReDim Preserve selMini(0 To b)
        ReDim Preserve selMiniFatta(0 To b)
    End If
    If selMiniFatta(b) = False Then
        selMiniFatta(b) = True
        Dim p As String = SelFileScheda(b, "foto")
        If p = "" Then
            p = SelFileScheda(b, "pratico")
        End If
        selMini(b) = SelCaricaRidotta(p, SEL_MINI_W, SEL_MINI_H)
    End If
    Return selMini(b)
End Function

Sub SelLiberaMiniature()
    For b As Long = 0 To UBound(selMini)
        If selMini(b) <> NULL Then
            DeleteObject(selMini(b))
            selMini(b) = NULL
        End If
        selMiniFatta(b) = False
    Next
    If selGrande <> NULL Then
        DeleteObject(selGrande)
        selGrande = NULL
    End If
    selGrandeChiave = ""
End Sub

Sub SelDisegnaCella(ByVal dc As HDC, ByVal b As Long, ByVal x As Long, ByVal y As Long)
    Dim cella As RECT
    cella.left = x
    cella.top = y
    cella.right = x + SEL_CELLA_W - 4
    cella.bottom = y + SEL_CELLA_H - 4
    If b = selScelta Then
        Dim sf As HBRUSH = CreateSolidBrush(Colore(222, 235, 252))
        FillRect(dc, @cella, sf)
        DeleteObject(sf)
        Dim bordo As HBRUSH = CreateSolidBrush(Colore(0, 103, 192))
        FrameRect(dc, @cella, bordo)
        DeleteObject(bordo)
    Else
        Dim bordo As HBRUSH = CreateSolidBrush(Colore(225, 225, 225))
        FrameRect(dc, @cella, bordo)
        DeleteObject(bordo)
    End If
    Dim mini As HBITMAP = SelMiniatura(b)
    If mini <> NULL Then
        SelDisegnaCentrata(dc, mini, x + 6, y + 6, SEL_CELLA_W - 16, SEL_MINI_H)
    Else
        SelectObject(dc, selFontPiccolo)
        SetTextColor(dc, Colore(150, 150, 150))
        Dim rn As RECT
        rn.left = x + 6
        rn.top = y + 6
        rn.right = x + SEL_CELLA_W - 10
        rn.bottom = y + 6 + SEL_MINI_H
        Dim tn As String = TX("sel.senza_foto", "foto non disponibile")
        DrawText(dc, StrPtr(tn), -1, @rn, DT_CENTER Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX)
    End If
    Dim rt As RECT
    rt.left = x + 4
    rt.top = y + SEL_MINI_H + 12
    rt.right = x + SEL_CELLA_W - 8
    rt.bottom = y + SEL_CELLA_H - 26
    SelectObject(dc, selFontGrassetto)
    SetTextColor(dc, Colore(30, 30, 30))
    Dim nome As String = SelNomeScheda(b)
    DrawText(dc, StrPtr(nome), -1, @rt, DT_CENTER Or DT_WORDBREAK Or DT_END_ELLIPSIS Or DT_NOPREFIX)
    rt.top = y + SEL_CELLA_H - 26
    rt.bottom = y + SEL_CELLA_H - 8
    SelectObject(dc, selFontPiccolo)
    SetTextColor(dc, Colore(100, 100, 100))
    Dim mc As String = SelNomeMicro(b)
    DrawText(dc, StrPtr(mc), -1, @rt, DT_CENTER Or DT_SINGLELINE Or DT_END_ELLIPSIS Or DT_NOPREFIX)
End Sub

Sub SelDisegnaBarra(ByVal dc As HDC, ByRef rc As RECT)
    Dim rb As RECT
    rb.left = rc.right - SEL_BARRA
    rb.right = rc.right
    rb.top = 0
    rb.bottom = rc.bottom
    Dim fondo As HBRUSH = CreateSolidBrush(Colore(236, 238, 242))
    FillRect(dc, @rb, fondo)
    DeleteObject(fondo)
    If SelScrollMassimo(rc.bottom) = 0 Then
        Exit Sub
    End If
    Dim yc As Long
    Dim hc As Long
    SelBarraGeometria(rc.bottom, yc, hc)
    Dim pc As HBRUSH = CreateSolidBrush(IIf(selTrascina, Colore(0, 84, 166), Colore(70, 120, 190)))
    Dim pn As HPEN = CreatePen(PS_SOLID, 1, IIf(selTrascina, Colore(0, 84, 166), Colore(70, 120, 190)))
    Dim vb As HGDIOBJ = SelectObject(dc, pc)
    Dim vp As HGDIOBJ = SelectObject(dc, pn)
    RoundRect(dc, rb.left + 3, yc + 2, rb.right - 3, yc + hc - 2, 8, 8)
    SelectObject(dc, vb)
    SelectObject(dc, vp)
    DeleteObject(pc)
    DeleteObject(pn)
End Sub

Function WndProcSelGriglia(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dcF As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim dc As HDC = CreateCompatibleDC(dcF)
            Dim bm As HBITMAP = CreateCompatibleBitmap(dcF, rc.right, rc.bottom)
            Dim bmV As HGDIOBJ = SelectObject(dc, bm)
            Dim fV As HGDIOBJ = SelectObject(dc, hFontUI)
            Dim bianco As HBRUSH = CreateSolidBrush(Colore(255, 255, 255))
            FillRect(dc, @rc, bianco)
            DeleteObject(bianco)
            SetBkMode(dc, TRANSPARENT)
            If selVisN = 0 Then
                SetTextColor(dc, Colore(90, 90, 90))
                Dim t As String = TX("sel.nessuna", "Nessuna scheda corrisponde ai filtri scelti.")
                Dim r2 As RECT = rc
                r2.right -= SEL_BARRA
                DrawText(dc, StrPtr(t), -1, @r2, DT_CENTER Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX)
            End If
            Dim primaRiga As Long = selScrollY \ SEL_CELLA_H
            Dim ultimaRiga As Long = (selScrollY + rc.bottom) \ SEL_CELLA_H
            For rg As Long = primaRiga To ultimaRiga
                For cl As Long = 0 To SEL_COLONNE - 1
                    Dim i As Long = rg * SEL_COLONNE + cl
                    If i >= selVisN Then
                        Exit For
                    End If
                    SelDisegnaCella(dc, selVis(i), cl * SEL_CELLA_W + 2, rg * SEL_CELLA_H + 2 - selScrollY)
                Next
            Next
            SelDisegnaBarra(dc, rc)
            BitBlt(dcF, 0, 0, rc.right, rc.bottom, dc, 0, 0, SRCCOPY)
            SelectObject(dc, fV)
            SelectObject(dc, bmV)
            DeleteObject(bm)
            DeleteDC(dc)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_LBUTTONDOWN, WM_LBUTTONDBLCLK
            Dim x As Long = CShort(LOWORD(lParam))
            Dim y As Long = CShort(HIWORD(lParam))
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            If x >= rc.right - SEL_BARRA Then
                If SelScrollMassimo(rc.bottom) > 0 Then
                    Dim yc As Long
                    Dim hc As Long
                    SelBarraGeometria(rc.bottom, yc, hc)
                    If y < yc Then
                        SelImpostaScroll(selScrollY - rc.bottom + SEL_CELLA_H \ 2)
                    ElseIf y >= yc + hc Then
                        SelImpostaScroll(selScrollY + rc.bottom - SEL_CELLA_H \ 2)
                    Else
                        selTrascina = True
                        selTrascinaY0 = y
                        selScrollY0 = selScrollY
                        SetCapture(hWin)
                        InvalidateRect(hWin, NULL, FALSE)
                    End If
                End If
                Return 0
            End If
            Dim col As Long = x \ SEL_CELLA_W
            Dim rig As Long = (y + selScrollY) \ SEL_CELLA_H
            If col < SEL_COLONNE Then
                Dim i As Long = rig * SEL_COLONNE + col
                If i < selVisN Then
                    SelMostraScheda(selVis(i), True)
                    If msg = WM_LBUTTONDBLCLK AndAlso selModo = 1 Then
                        PostMessage(hSel, WM_COMMAND, MAKEWPARAM(IDC_SEL_CREA, BN_CLICKED), 0)
                    End If
                End If
            End If
            Return 0
        Case WM_MOUSEMOVE
            If selTrascina Then
                Dim rc As RECT
                GetClientRect(hWin, @rc)
                Dim yc As Long
                Dim hc As Long
                SelBarraGeometria(rc.bottom, yc, hc)
                Dim corsa As Long = rc.bottom - hc
                If corsa > 0 Then
                    Dim y As Long = CShort(HIWORD(lParam))
                    SelImpostaScroll(selScrollY0 + CLng(CDbl(y - selTrascinaY0) * SelScrollMassimo(rc.bottom) / corsa))
                End If
            End If
            Return 0
        Case WM_LBUTTONUP
            If selTrascina Then
                selTrascina = False
                ReleaseCapture()
                InvalidateRect(hWin, NULL, FALSE)
            End If
            Return 0
        Case WM_MOUSEWHEEL
            Dim d As Long = CShort(HIWORD(wParam))
            SelImpostaScroll(selScrollY - (d * (SEL_CELLA_H \ 2)) \ 120)
            Return 0
        Case WM_ERASEBKGND
            Return 1
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub SelAggiornaScorrimento()
    selTrascina = False
    If hSelGriglia <> NULL Then
        Dim rc As RECT
        GetClientRect(hSelGriglia, @rc)
        Dim m As Long = SelScrollMassimo(rc.bottom)
        If selScrollY > m Then
            selScrollY = m
        End If
        If selScrollY < 0 Then
            selScrollY = 0
        End If
        InvalidateRect(hSelGriglia, NULL, FALSE)
    End If
End Sub

Sub SelMostraNellaGriglia(ByVal b As Long)
    For i As Long = 0 To selVisN - 1
        If selVis(i) = b Then
            Dim rc As RECT
            GetClientRect(hSelGriglia, @rc)
            Dim y As Long = (i \ SEL_COLONNE) * SEL_CELLA_H
            If y < selScrollY Then
                SelImpostaScroll(y)
            ElseIf y + SEL_CELLA_H > selScrollY + rc.bottom Then
                SelImpostaScroll(y + SEL_CELLA_H - rc.bottom + 4)
            End If
            Exit Sub
        End If
    Next
End Sub

Dim Shared selTabEt() As String
Dim Shared selTabVal() As String
Dim Shared selTabN As Long

Sub SelTabAggiungi(ByRef et As String, ByRef v As String)
    If v = "" Then
        Exit Sub
    End If
    ReDim Preserve selTabEt(0 To selTabN)
    ReDim Preserve selTabVal(0 To selTabN)
    selTabEt(selTabN) = et
    selTabVal(selTabN) = v
    selTabN += 1
End Sub

Sub SelPreparaTabella(ByVal b As Long)
    selTabN = 0
    Erase selTabEt
    Erase selTabVal
    If b < 0 Then
        Exit Sub
    End If
    SelTabAggiungi("", TX("sel.sez_scheda", "Scheda"))
    SelTabAggiungi(TX("sel.produttore", "Produttore"), SJTestoDi(selSNodo(b), "produttore"))
    SelTabAggiungi(TX("sel.codice", "Codice"), SJTestoDi(selSNodo(b), "codice"))
    For g As Long = 0 To selGrN - 1
        If selGrId(g) <> "scheda" Then
            Continue For
        End If
        For c As Long = 0 To selCN - 1
            If selCGruppo(c) = selGrId(g) AndAlso selCChiave(c) <> "produttore" AndAlso selCChiave(c) <> "descrizione" AndAlso selCTipo(c) <> "file" Then
                SelTabAggiungi(selCEt(c), SelTestoCampo(b, c))
            End If
        Next
    Next
    SelTabAggiungi(TX("sel.note", "Note"), SJTestoDi(selSNodo(b), "note"))
    SelTabAggiungi("", TX("sel.sez_micro", "Microcontrollore"))
    SelTabAggiungi(TX("sel.nome", "Nome"), SelNomeMicro(b))
    If selSMicro(b) >= 0 Then
        SelTabAggiungi(TX("sel.produttore", "Produttore"), SJTestoDi(selMNodo(selSMicro(b)), "produttore"))
        SelTabAggiungi(TX("sel.famiglia", "Famiglia"), SJTestoDi(selMNodo(selSMicro(b)), "famiglia"))
    Else
        SelTabAggiungi(TX("sel.attenzione", "Attenzione"), TX("sel.micro_manca", "il microcontrollore non è nel database"))
    End If
    For g As Long = 0 To selGrN - 1
        If selGrId(g) = "scheda" OrElse selGrId(g) = "file" Then
            Continue For
        End If
        For c As Long = 0 To selCN - 1
            If selCGruppo(c) = selGrId(g) AndAlso selCTipo(c) <> "file" Then
                Dim v As String = SelTestoCampo(b, c)
                If selCChiave(c) = "datasheet" Then
                    Continue For
                End If
                SelTabAggiungi(selCEt(c), v)
            End If
        Next
    Next
    If selSMicro(b) >= 0 Then
        SelTabAggiungi(TX("sel.note", "Note"), SJTestoDi(selMNodo(selSMicro(b)), "note"))
    End If
    Dim d As String = SJTestoDi(selSNodo(b), "descrizione")
    If d <> "" Then
        SelTabAggiungi("", TX("sel.descrizione", "Descrizione"))
        SelTabAggiungi(" ", d)
    End If
End Sub

Function SelDisegnaTabella(ByVal dc As HDC, ByRef rc As RECT, ByVal inizio As Long, ByVal disegna As Boolean) As Long
    Dim y As Long = rc.top + 6
    Dim colEt As Long = 165
    For i As Long = inizio To selTabN - 1
        Dim titolo As Boolean = CBool(selTabEt(i) = "")
        Dim rv As RECT
        If titolo Then
            SelectObject(dc, selFontGrassetto)
            rv.left = rc.left + 8
        ElseIf selTabEt(i) = " " Then
            SelectObject(dc, hFontUI)
            rv.left = rc.left + 8
        Else
            SelectObject(dc, hFontUI)
            rv.left = rc.left + 8 + colEt
        End If
        rv.right = rc.right - 8
        rv.top = 0
        rv.bottom = 0
        DrawText(dc, StrPtr(selTabVal(i)), -1, @rv, DT_CALCRECT Or DT_WORDBREAK Or DT_NOPREFIX)
        Dim alto As Long = rv.bottom - rv.top + IIf(titolo, 10, 4)
        If titolo = False AndAlso selTabEt(i) <> " " Then
            Dim rm As RECT
            rm.left = rc.left + 8
            rm.right = rc.left + 4 + colEt
            DrawText(dc, StrPtr(selTabEt(i)), -1, @rm, DT_CALCRECT Or DT_WORDBREAK Or DT_NOPREFIX)
            If rm.bottom - rm.top + 4 > alto Then
                alto = rm.bottom - rm.top + 4
            End If
        End If
        If y + alto > rc.bottom - 4 AndAlso i > inizio Then
            Return i
        End If
        If disegna Then
            If titolo Then
                Dim rt As RECT
                rt.left = rc.left + 2
                rt.right = rc.right - 2
                rt.top = y
                rt.bottom = y + alto - 2
                Dim sf As HBRUSH = CreateSolidBrush(Colore(235, 240, 247))
                FillRect(dc, @rt, sf)
                DeleteObject(sf)
                SetTextColor(dc, Colore(0, 70, 140))
                rv.top = y + 4
            Else
                SetTextColor(dc, Colore(30, 30, 30))
                rv.top = y
                If selTabEt(i) <> " " Then
                    Dim re As RECT
                    re.left = rc.left + 8
                    re.right = rc.left + 4 + colEt
                    re.top = y
                    re.bottom = y + alto
                    SetTextColor(dc, Colore(90, 90, 90))
                    DrawText(dc, StrPtr(selTabEt(i)), -1, @re, DT_WORDBREAK Or DT_NOPREFIX)
                    SetTextColor(dc, Colore(20, 20, 20))
                End If
            End If
            rv.bottom = rv.top + (rv.bottom - 0) + 2
            rv.right = rc.right - 8
            DrawText(dc, StrPtr(selTabVal(i)), -1, @rv, DT_WORDBREAK Or DT_NOPREFIX)
        End If
        y += alto
    Next
    Return selTabN
End Function

Function SelFileVista(ByVal b As Long, ByVal vista As Long) As String
    Select Case vista
        Case 0
            Return SelFileScheda(b, "foto")
        Case 1
            Return SelFileScheda(b, "pratico")
        Case 2
            Return SelFileScheda(b, "schema_img")
    End Select
    Return ""
End Function

Sub SelAggiornaPulsantiTabella()
    Dim vis As Long = IIf(selVista = 3 AndAlso selTabPagine > 1, SW_SHOW, SW_HIDE)
    ShowWindow(GetDlgItem(hSel, IDC_SEL_TAB_PREC), vis)
    ShowWindow(GetDlgItem(hSel, IDC_SEL_TAB_SUCC), vis)
    EnableWindow(GetDlgItem(hSel, IDC_SEL_TAB_PREC), IIf(selTabPagina > 0, TRUE, FALSE))
    EnableWindow(GetDlgItem(hSel, IDC_SEL_TAB_SUCC), IIf(selTabPagina < selTabPagine - 1, TRUE, FALSE))
End Sub

Function WndProcSelDett(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dc As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim bianco As HBRUSH = CreateSolidBrush(Colore(255, 255, 255))
            FillRect(dc, @rc, bianco)
            DeleteObject(bianco)
            SetBkMode(dc, TRANSPARENT)
            Dim b As Long = selScelta
            If b < 0 Then
                EndPaint(hWin, @ps)
                Return 0
            End If
            If selVista = 3 Then
                Dim inizi(0 To 63) As Long
                Dim np As Long = 0
                Dim r As Long = 0
                Do While r < selTabN AndAlso np < 64
                    inizi(np) = r
                    np += 1
                    r = SelDisegnaTabella(dc, rc, r, False)
                Loop
                If np = 0 Then
                    np = 1
                End If
                selTabPagine = np
                If selTabPagina >= np Then
                    selTabPagina = np - 1
                End If
                SelDisegnaTabella(dc, rc, inizi(selTabPagina), True)
                If np > 1 Then
                    SelectObject(dc, selFontPiccolo)
                    SetTextColor(dc, Colore(110, 110, 110))
                    Dim rp As RECT = rc
                    rp.top = rc.bottom - 18
                    rp.right = rc.right - 8
                    Dim tp As String = TX("sel.pagina", "Pagina") & " " & (selTabPagina + 1) & " " & TX("sel.di", "di") & " " & np
                    DrawText(dc, StrPtr(tp), -1, @rp, DT_RIGHT Or DT_SINGLELINE Or DT_NOPREFIX)
                End If
                SelAggiornaPulsantiTabella()
            Else
                Dim chiave As String = selSId(b) & "|" & selVista
                If chiave <> selGrandeChiave Then
                    If selGrande <> NULL Then
                        DeleteObject(selGrande)
                    End If
                    selGrande = SelCaricaRidotta(SelFileVista(b, selVista), rc.right - 8, rc.bottom - 8)
                    selGrandeChiave = chiave
                End If
                If selGrande <> NULL Then
                    SelDisegnaCentrata(dc, selGrande, 4, 4, rc.right - 8, rc.bottom - 8)
                Else
                    SelectObject(dc, hFontUI)
                    SetTextColor(dc, Colore(120, 120, 120))
                    Dim t As String = TX("sel.immagine_manca", "Immagine non disponibile per questa scheda.")
                    Dim r2 As RECT = rc
                    DrawText(dc, StrPtr(t), -1, @r2, DT_CENTER Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX)
                End If
            End If
            EndPaint(hWin, @ps)
            Return 0
        Case WM_LBUTTONDOWN
            If selScelta >= 0 AndAlso selVista < 3 Then
                Dim f As String = SelFileVista(selScelta, selVista)
                If f <> "" Then
                    ShellExecute(hSel, "open", StrPtr(f), NULL, NULL, SW_SHOWNORMAL)
                End If
            End If
            Return 0
        Case WM_ERASEBKGND
            Return 1
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function SelIndicePico(ByRef id As String, ByVal perMmb As Boolean) As Long
    Select Case LCase(id)
        Case "raspberry-pi-pico"
            Return 0
        Case "raspberry-pi-pico-w"
            Return 1
        Case "raspberry-pi-pico-2"
            Return 2
        Case "raspberry-pi-pico-2-w"
            Return IIf(perMmb, 3, 4)
    End Select
    Return -1
End Function

Sub SelRiempiTipi(ByVal b As Long)
    Dim h As HWND = GetDlgItem(hSel, IDC_SEL_TIPO)
    SendMessage(h, CB_RESETCONTENT, 0, 0)
    selTipiN = 0
    Erase selTipiCod
    If b < 0 Then
        Exit Sub
    End If
    Dim voci(0 To 7) As String
    Dim codici(0 To 7) As String
    Dim n As Long = 0
    Dim tn As String = SJTestoDi(selSNodo(b), "teensy")
    If tn <> "" Then
        voci(n) = TX("tn.tipo", "Teensy: astrazione Arduino (Teensyduino) oppure SDK nativo (NXP)")
        codici(n) = "tn|" & tn
        n += 1
    End If
    Dim fq As String = SJTestoDi(selSNodo(b), "fqbn")
    If fq <> "" Then
        voci(n) = TX("pico.tipo_arduino", "Arduino: sketch .ino, compilato con Arduino CLI")
        codici(n) = "arduino|" & fq
        n += 1
    End If
    Dim ip As Long = SelIndicePico(selSId(b), False)
    If ip >= 0 Then
        voci(n) = TX("pico.tipo_pico", "Pico SDK: C/C++ nativo per Raspberry Pi Pico (CMake)")
        codici(n) = "pico|" & ip
        n += 1
        voci(n) = TX("mmb.tipo", "MMBasic (PicoMite): BASIC interpretato sul Raspberry Pi Pico")
        codici(n) = "mmb|" & SelIndicePico(selSId(b), True)
        n += 1
    End If
    Dim mcu As String = UCase(SelNomeMicro(b))
    If Left(mcu, 5) = "STM32" AndAlso Left(mcu, 7) <> "STM32MP" Then
        Dim pnum As String = UCase(SostituisciTesto(SJTestoDi(selSNodo(b), "codice"), "-", "_"))
        voci(n) = TX("stm.tipo", "STM32: astrazione Arduino oppure SDK nativo (CMSIS, HAL/LL di ST)")
        codici(n) = "stm|" & pnum & "|" & mcu
        n += 1
    End If
    If selSMicro(b) >= 0 AndAlso Left(SJTestoDi(selMNodo(selSMicro(b)), "core"), 3) = "AVR" Then
        voci(n) = TX("avr.tipo", "AVR C Studio: C/C++ per i microcontrollori AVR (avr-gcc, avr-libc)")
        codici(n) = "avr|" & LCase(selMId(selSMicro(b)))
        n += 1
    End If
    If n = 0 Then
        Dim t As String = TX("sel.nessun_tipo", "(Ratio non ha ancora un compilatore per questa scheda)")
        SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
        SendMessage(h, CB_SETCURSEL, 0, 0)
        EnableWindow(h, FALSE)
        EnableWindow(GetDlgItem(hSel, IDC_SEL_CREA), FALSE)
        Exit Sub
    End If
    EnableWindow(h, TRUE)
    EnableWindow(GetDlgItem(hSel, IDC_SEL_CREA), TRUE)
    ReDim selTipiCod(0 To n - 1)
    For k As Long = 0 To n - 1
        SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(voci(k))))
        selTipiCod(k) = codici(k)
    Next
    selTipiN = n
    SendMessage(h, CB_SETCURSEL, 0, 0)
End Sub

Sub SelMostraScheda(ByVal b As Long, ByVal inStoria As Boolean)
    selScelta = b
    Dim t As String
    If b >= 0 Then
        t = SelNomeScheda(b)
    End If
    SetWindowText(GetDlgItem(hSel, IDC_SEL_TITOLO), StrPtr(t))
    SelPreparaTabella(b)
    selTabPagina = 0
    SelRiempiTipi(b)
    SelAggiornaUsa(b)
    Dim haPin As Boolean = CBool(b >= 0) AndAlso CBool(SelFileScheda(b, "pratico_pdf") <> "")
    Dim haSch As Boolean = CBool(b >= 0) AndAlso CBool(SelFileScheda(b, "schema") <> "")
    Dim haDs As Boolean = CBool(b >= 0) AndAlso CBool(SelTesto(b, "datasheet") <> "")
    EnableWindow(GetDlgItem(hSel, IDC_SEL_PDF_PIN), IIf(haPin, TRUE, FALSE))
    EnableWindow(GetDlgItem(hSel, IDC_SEL_PDF_SCHEMA), IIf(haSch, TRUE, FALSE))
    EnableWindow(GetDlgItem(hSel, IDC_SEL_DATASHEET), IIf(haDs, TRUE, FALSE))
    EnableWindow(GetDlgItem(hSel, IDC_SEL_CREA_PDF), IIf(b >= 0, TRUE, FALSE))
    EnableWindow(GetDlgItem(hSel, IDC_SEL_MODIFICA), IIf(b >= 0, TRUE, FALSE))
    SelAggiornaPulsantiTabella()
    InvalidateRect(hSelGriglia, NULL, TRUE)
    InvalidateRect(hSelDett, NULL, TRUE)
End Sub

Sub SelImpostaVista(ByVal v As Long)
    selVista = v
    selTabPagina = 0
    CheckDlgButton(hSel, IDC_SEL_V_FOTO, IIf(v = 0, BST_CHECKED, BST_UNCHECKED))
    CheckDlgButton(hSel, IDC_SEL_V_PIN, IIf(v = 1, BST_CHECKED, BST_UNCHECKED))
    CheckDlgButton(hSel, IDC_SEL_V_SCHEMA, IIf(v = 2, BST_CHECKED, BST_UNCHECKED))
    CheckDlgButton(hSel, IDC_SEL_V_DATI, IIf(v = 3, BST_CHECKED, BST_UNCHECKED))
    SelAggiornaPulsantiTabella()
    InvalidateRect(hSelDett, NULL, TRUE)
End Sub

Declare Sub SelCreaPdf(ByVal proprietario As HWND, ByVal b As Long)
Declare Function SelApriEditor(ByVal proprietario As HWND, ByVal b As Long, ByVal nuova As Boolean) As Boolean

Sub SelRicarica()
    Dim idScelto As String
    If selScelta >= 0 Then
        idScelto = selSId(selScelta)
    End If
    SelLiberaMiniature()
    SelCaricaDatabase()
    ReDim selMini(0 To IIf(selSN > 0, selSN - 1, 0))
    ReDim selMiniFatta(0 To IIf(selSN > 0, selSN - 1, 0))
    selScelta = SelTrovaScheda(idScelto)
End Sub

Sub SelLinea(ByVal dc As HDC, ByVal x0 As Long, ByVal y0 As Long, ByVal x1 As Long, ByVal y1 As Long)
    MoveToEx(dc, x0, y0, NULL)
    LineTo(dc, x1, y1)
End Sub

Sub SelArco(ByVal dc As HDC, ByVal cx As Long, ByVal cy As Long, ByVal r As Long, ByVal a0 As Double, ByVal a1 As Double)
    Const PASSI = 12
    For k As Long = 0 To PASSI
        Dim a As Double = (a0 + (a1 - a0) * k / PASSI) * 3.14159265 / 180
        Dim x As Long = cx + CLng(r * Cos(a))
        Dim y As Long = cy - CLng(r * Sin(a))
        If k = 0 Then
            MoveToEx(dc, x, y, NULL)
        Else
            LineTo(dc, x, y)
        End If
    Next
End Sub

Sub SelDisegnaIconaGruppo(ByVal dc As HDC, ByRef id As String, ByVal cx As Long, ByVal cy As Long)
    Dim scuro As COLORREF = Colore(45, 55, 75)
    Dim pn As HPEN = CreatePen(PS_SOLID, 1, scuro)
    Dim pn2 As HPEN = CreatePen(PS_SOLID, 2, scuro)
    Dim vp As HGDIOBJ = SelectObject(dc, pn)
    Dim nero As HBRUSH = CreateSolidBrush(Colore(45, 50, 60))
    Dim chiaro As HBRUSH = CreateSolidBrush(Colore(255, 255, 255))
    Dim argento As HBRUSH = CreateSolidBrush(Colore(185, 190, 198))
    Dim oro As HBRUSH = CreateSolidBrush(Colore(214, 168, 60))
    Dim verde As HBRUSH = CreateSolidBrush(Colore(40, 130, 80))
    Dim blu As HBRUSH = CreateSolidBrush(Colore(60, 110, 190))
    Dim vb As HGDIOBJ = SelectObject(dc, nero)
    Select Case id
        Case "processore"
            SelectObject(dc, argento)
            For k As Long = 0 To 3
                Dim d As Long = -6 + k * 4
                Rectangle(dc, cx + d - 1, cy - 11, cx + d + 2, cy - 6)
                Rectangle(dc, cx + d - 1, cy + 7, cx + d + 2, cy + 12)
                Rectangle(dc, cx - 11, cy + d - 1, cx - 6, cy + d + 2)
                Rectangle(dc, cx + 7, cy + d - 1, cx + 12, cy + d + 2)
            Next
            SelectObject(dc, nero)
            Rectangle(dc, cx - 8, cy - 8, cx + 9, cy + 9)
            SelectObject(dc, argento)
            Ellipse(dc, cx - 6, cy - 6, cx - 2, cy - 2)
        Case "memoria"
            SelectObject(dc, verde)
            Rectangle(dc, cx - 12, cy - 7, cx + 13, cy + 7)
            SelectObject(dc, nero)
            For k As Long = 0 To 2
                Rectangle(dc, cx - 10 + k * 8, cy - 5, cx - 4 + k * 8, cy + 2)
            Next
            SelectObject(dc, oro)
            For k As Long = 0 To 5
                Rectangle(dc, cx - 11 + k * 4, cy + 4, cx - 9 + k * 4, cy + 7)
            Next
        Case "analogico"
            SelectObject(dc, pn2)
            SelLinea(dc, cx - 12, cy - 4, cx - 7, cy - 4)
            SelLinea(dc, cx - 12, cy + 4, cx - 7, cy + 4)
            SelLinea(dc, cx + 7, cy, cx + 12, cy)
            SelectObject(dc, pn)
            SelectObject(dc, chiaro)
            Dim tri(0 To 2) As Point
            tri(0).x = cx - 7
            tri(0).y = cy - 10
            tri(1).x = cx - 7
            tri(1).y = cy + 10
            tri(2).x = cx + 8
            tri(2).y = cy
            Polygon(dc, @tri(0), 3)
            SelLinea(dc, cx - 5, cy - 4, cx - 1, cy - 4)
            SelLinea(dc, cx - 5, cy + 4, cx - 1, cy + 4)
            SelLinea(dc, cx - 3, cy + 2, cx - 3, cy + 7)
        Case "comunicazione"
            SelectObject(dc, blu)
            Ellipse(dc, cx - 12, cy - 3, cx - 6, cy + 3)
            Ellipse(dc, cx + 6, cy - 3, cx + 12, cy + 3)
            Dim fulmine As HBRUSH = CreateSolidBrush(Colore(240, 180, 20))
            Dim pf As HPEN = CreatePen(PS_SOLID, 1, Colore(190, 120, 0))
            SelectObject(dc, fulmine)
            SelectObject(dc, pf)
            Dim z(0 To 5) As Point
            z(0).x = cx - 6
            z(0).y = cy - 1
            z(1).x = cx + 1
            z(1).y = cy - 7
            z(2).x = cx
            z(2).y = cy - 1
            z(3).x = cx + 6
            z(3).y = cy + 1
            z(4).x = cx - 1
            z(4).y = cy + 7
            z(5).x = cx
            z(5).y = cy + 1
            Polygon(dc, @z(0), 6)
            SelectObject(dc, pn)
            SelectObject(dc, nero)
            DeleteObject(fulmine)
            DeleteObject(pf)
        Case "senzafili"
            SelectObject(dc, pn2)
            SelLinea(dc, cx, cy - 2, cx, cy + 11)
            SelLinea(dc, cx - 5, cy + 11, cx + 5, cy + 11)
            SelectObject(dc, pn)
            SelectObject(dc, blu)
            Ellipse(dc, cx - 2, cy - 5, cx + 3, cy)
            SelectObject(dc, pn2)
            SelArco(dc, cx, cy - 3, 6, -45, 45)
            SelArco(dc, cx, cy - 3, 6, 135, 225)
            SelArco(dc, cx, cy - 3, 11, -45, 45)
            SelArco(dc, cx, cy - 3, 11, 135, 225)
            SelectObject(dc, pn)
        Case "altro"
            Dim ing(0 To 31) As Point
            For k As Long = 0 To 31
                Dim a As Double = k * 3.14159265 / 16
                Dim r As Long = IIf(((k \ 2) Mod 2) = 0, 11, 8)
                ing(k).x = cx + CLng(r * Cos(a))
                ing(k).y = cy - CLng(r * Sin(a))
            Next
            SelectObject(dc, argento)
            Polygon(dc, @ing(0), 32)
            SelectObject(dc, chiaro)
            Ellipse(dc, cx - 4, cy - 4, cx + 5, cy + 5)
        Case "scheda"
            SelectObject(dc, verde)
            RoundRect(dc, cx - 12, cy - 9, cx + 13, cy + 10, 4, 4)
            SelectObject(dc, oro)
            Ellipse(dc, cx - 10, cy - 7, cx - 6, cy - 3)
            Ellipse(dc, cx + 7, cy - 7, cx + 11, cy - 3)
            Ellipse(dc, cx - 10, cy + 4, cx - 6, cy + 8)
            Ellipse(dc, cx + 7, cy + 4, cx + 11, cy + 8)
            SelectObject(dc, nero)
            Rectangle(dc, cx - 4, cy - 4, cx + 5, cy + 5)
        Case Else
            SelectObject(dc, chiaro)
            Dim pag(0 To 4) As Point
            pag(0).x = cx - 8
            pag(0).y = cy - 11
            pag(1).x = cx + 3
            pag(1).y = cy - 11
            pag(2).x = cx + 9
            pag(2).y = cy - 5
            pag(3).x = cx + 9
            pag(3).y = cy + 11
            pag(4).x = cx - 8
            pag(4).y = cy + 11
            Polygon(dc, @pag(0), 5)
            SelLinea(dc, cx + 3, cy - 11, cx + 3, cy - 5)
            SelLinea(dc, cx + 3, cy - 5, cx + 9, cy - 5)
            For k As Long = 0 To 3
                SelLinea(dc, cx - 5, cy - 1 + k * 3, cx + 6, cy - 1 + k * 3)
            Next
    End Select
    SelectObject(dc, vb)
    SelectObject(dc, vp)
    DeleteObject(pn)
    DeleteObject(pn2)
    DeleteObject(nero)
    DeleteObject(chiaro)
    DeleteObject(argento)
    DeleteObject(oro)
    DeleteObject(verde)
    DeleteObject(blu)
End Sub

Sub SelDisegnaVoceGruppo(ByVal dis As DRAWITEMSTRUCT Ptr)
    Dim dc As HDC = dis->hDC
    Dim rc As RECT = dis->rcItem
    Dim i As Long = dis->itemID
    If i < 0 OrElse i >= selGruppoFN Then
        Exit Sub
    End If
    Dim g As Long = selGruppoF(i)
    Dim scelta As Boolean = ((dis->itemState And ODS_SELECTED) <> 0)
    Dim fondo As HBRUSH = CreateSolidBrush(IIf(scelta, Colore(210, 228, 250), Colore(255, 255, 255)))
    FillRect(dc, @rc, fondo)
    DeleteObject(fondo)
    If scelta Then
        Dim barra As RECT = rc
        barra.right = barra.left + 4
        Dim accento As HBRUSH = CreateSolidBrush(Colore(0, 95, 184))
        FillRect(dc, @barra, accento)
        DeleteObject(accento)
    End If
    If i < selGruppoFN - 1 Then
        Dim linea As HPEN = CreatePen(PS_SOLID, 1, Colore(220, 224, 230))
        Dim vp As HGDIOBJ = SelectObject(dc, linea)
        SelLinea(dc, rc.left + 8, rc.bottom - 1, rc.right - 8, rc.bottom - 1)
        SelectObject(dc, vp)
        DeleteObject(linea)
    End If
    SelDisegnaIconaGruppo(dc, selGrId(g), rc.left + 24, (rc.top + rc.bottom) \ 2)
    SetBkMode(dc, TRANSPARENT)
    SetTextColor(dc, Colore(20, 20, 20))
    Dim fV As HGDIOBJ = SelectObject(dc, IIf(scelta, selFontGrassetto, hFontUI))
    Dim rt As RECT = rc
    rt.left += 48
    Dim t As String = selGrEt(g)
    DrawText(dc, StrPtr(t), -1, @rt, DT_SINGLELINE Or DT_VCENTER Or DT_NOPREFIX)
    Dim n As Long = SelAttiviNelGruppo(g)
    If n > 0 Then
        Dim rn As RECT = rc
        rn.right -= 10
        SetTextColor(dc, Colore(0, 95, 184))
        SelectObject(dc, selFontGrassetto)
        Dim tn As String = n & " " & IIf(n = 1, TX("sel.filtro_attivo", "filtro"), TX("sel.filtri_attivi", "filtri"))
        DrawText(dc, StrPtr(tn), -1, @rn, DT_SINGLELINE Or DT_VCENTER Or DT_RIGHT Or DT_NOPREFIX)
    End If
    SelectObject(dc, fV)
End Sub

Function WndProcSelettore(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_CREATE
            hSel = hWin
            hGenitoreControlli = hWin
            CreaControllo("STATIC", TX("sel.cerca", "Cerca:"), SS_LEFT, SEL_SX, 14, 55, 20, -1)
            CreaControllo("EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, SEL_SX + 58, 10, SEL_SW - 58, 24, IDC_SEL_CERCA, WS_EX_CLIENTEDGE)
            SelCreaFiltri()
            Dim altoGr As Long = selGruppoFN * SEL_VOCE_GRUPPO + 4
            CreaControllo("LISTBOX", "", LBS_NOTIFY Or LBS_NOINTEGRALHEIGHT Or LBS_OWNERDRAWFIXED Or WS_TABSTOP, SEL_SX, 44, SEL_SW, altoGr, IDC_SEL_GRUPPI, WS_EX_CLIENTEDGE)
            SendMessage(GetDlgItem(hWin, IDC_SEL_GRUPPI), LB_SETITEMHEIGHT, 0, SEL_VOCE_GRUPPO)
            selYFiltri = 44 + altoGr + 14
            selGruppoVisto = 0
            CreaControllo("BUTTON", TX("sel.azzera", "Azzera filtri"), BS_PUSHBUTTON Or WS_TABSTOP, SEL_SX, SEL_H - 40, 150, 30, IDC_SEL_AZZERA)
            CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX, SEL_CX, 14, SEL_CW, 20, IDC_SEL_CONTO)
            hSelGriglia = CreateWindowEx(WS_EX_CLIENTEDGE, @selClasseGriglia, NULL, WS_CHILD Or WS_VISIBLE, _
                                         SEL_CX, 40, SEL_CW, SEL_H - 40 - 10, hWin, Cast(HMENU, IDC_SEL_GRIGLIA), hIst, NULL)
            Dim ht As HWND = CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX Or SS_ENDELLIPSIS, SEL_DX, 10, SEL_DW, 26, IDC_SEL_TITOLO)
            SendMessage(ht, WM_SETFONT, Cast(WPARAM, selFontTitolo), TRUE)
            Dim wv As Long = (SEL_DW - 9) \ 4
            CreaControllo("BUTTON", TX("sel.foto", "Foto"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE Or WS_TABSTOP Or WS_GROUP, SEL_DX, 42, wv, 28, IDC_SEL_V_FOTO)
            CreaControllo("BUTTON", TX("sel.piedinatura", "Piedinatura"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE, SEL_DX + wv + 3, 42, wv, 28, IDC_SEL_V_PIN)
            CreaControllo("BUTTON", TX("sel.schema", "Schema"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE, SEL_DX + 2 * (wv + 3), 42, wv, 28, IDC_SEL_V_SCHEMA)
            CreaControllo("BUTTON", TX("sel.caratteristiche", "Caratteristiche"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE, SEL_DX + 3 * (wv + 3), 42, wv, 28, IDC_SEL_V_DATI)
            Dim yB As Long = SEL_H - 40 - 44 - 40 - 3 * 34
            hSelDett = CreateWindowEx(WS_EX_CLIENTEDGE, @selClasseDett, NULL, WS_CHILD Or WS_VISIBLE, _
                                      SEL_DX, 76, SEL_DW, yB - 32 - 76, hWin, Cast(HMENU, IDC_SEL_DETTAGLIO), hIst, NULL)
            CreaControllo("BUTTON", "<", BS_PUSHBUTTON, SEL_DX, yB - 28, 40, 24, IDC_SEL_TAB_PREC)
            CreaControllo("BUTTON", ">", BS_PUSHBUTTON, SEL_DX + 44, yB - 28, 40, 24, IDC_SEL_TAB_SUCC)
            Dim wb As Long = (SEL_DW - 6) \ 2
            CreaControllo("BUTTON", TX("sel.apri_pin_pdf", "Piedinatura completa (PDF)"), BS_PUSHBUTTON Or WS_TABSTOP, SEL_DX, yB, wb, 28, IDC_SEL_PDF_PIN)
            CreaControllo("BUTTON", TX("sel.apri_schema_pdf", "Schema elettrico (PDF)"), BS_PUSHBUTTON Or WS_TABSTOP, SEL_DX + wb + 6, yB, wb, 28, IDC_SEL_PDF_SCHEMA)
            CreaControllo("BUTTON", TX("sel.datasheet", "Datasheet del microcontrollore"), BS_PUSHBUTTON Or WS_TABSTOP, SEL_DX, yB + 34, wb, 28, IDC_SEL_DATASHEET)
            CreaControllo("BUTTON", TX("sel.crea_pdf", "Crea scheda tecnica PDF..."), BS_PUSHBUTTON Or WS_TABSTOP, SEL_DX + wb + 6, yB + 34, wb, 28, IDC_SEL_CREA_PDF)
            CreaControllo("BUTTON", TX("sel.modifica", "Modifica scheda..."), BS_PUSHBUTTON Or WS_TABSTOP, SEL_DX, yB + 68, wb, 28, IDC_SEL_MODIFICA)
            CreaControllo("BUTTON", TX("sel.nuova", "Nuova scheda..."), BS_PUSHBUTTON Or WS_TABSTOP, SEL_DX + wb + 6, yB + 68, wb, 28, IDC_SEL_NUOVA)
            CreaControllo("STATIC", TX("sel.tipo_progetto", "Tipo di progetto:"), SS_LEFT Or SS_NOPREFIX, SEL_DX, SEL_H - 40 - 44 - 40, SEL_DW, 38, IDC_SEL_ET_TIPO)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, SEL_DX, SEL_H - 40 - 44, SEL_DW, 200, IDC_SEL_TIPO)
            If selModo = 2 Then
                CreaControllo("BUTTON", TX("sel.usa_progetto", "Usa per questo progetto"), BS_DEFPUSHBUTTON Or WS_TABSTOP, SEL_DX, SEL_H - 40, 190, 30, IDC_SEL_USA)
                CreaControllo("BUTTON", TX("sel.crea_nuovo", "Crea nuovo progetto con questa scheda"), BS_PUSHBUTTON Or WS_TABSTOP, SEL_DX + 198, SEL_H - 40, SEL_W - 12 - 100 - 8 - SEL_DX - 198, 30, IDC_SEL_CREA)
            Else
                CreaControllo("BUTTON", TX("sel.crea_progetto", "Crea progetto"), BS_DEFPUSHBUTTON Or WS_TABSTOP, SEL_W - 12 - 100 - 8 - 150, SEL_H - 40, 150, 30, IDC_SEL_CREA)
            End If
            CreaControllo("BUTTON", TX("sel.chiudi", "Chiudi"), BS_PUSHBUTTON Or WS_TABSTOP, SEL_W - 12 - 100, SEL_H - 40, 100, 30, IDC_SEL_CHIUDI)
            If selPerProgetto = False Then
                ShowWindow(GetDlgItem(hWin, IDC_SEL_CREA), SW_HIDE)
                ShowWindow(GetDlgItem(hWin, IDC_SEL_TIPO), SW_HIDE)
                ShowWindow(GetDlgItem(hWin, IDC_SEL_ET_TIPO), SW_HIDE)
            End If
            SelDisponiFiltri()
            SelApplicaFiltri()
            SendMessage(GetDlgItem(hWin, IDC_SEL_GRUPPI), LB_SETCURSEL, 0, 0)
            If selScelta < 0 AndAlso selVisN > 0 Then
                selScelta = selVis(0)
            End If
            SelImpostaVista(selVista)
            SelMostraScheda(selScelta, True)
            SelMostraNellaGriglia(selScelta)
            SetFocus(GetDlgItem(hWin, IDC_SEL_CERCA))
            Return 0

        Case WM_COMMAND
            Dim id As Long = LOWORD(wParam)
            Dim notifica As Long = HIWORD(wParam)
            Dim kf As Long
            Dim rf As Long = SelRigaDiControllo(id, kf)
            If rf >= 0 Then
                Select Case selR(rf).ruolo(kf)
                    Case R_CHECK
                        If notifica = BN_CLICKED Then
                            SelDisponiFiltri()
                            SelApplicaFiltri()
                        End If
                    Case R_CASELLA
                        If notifica = BN_CLICKED Then
                            SelApplicaFiltri()
                        End If
                    Case R_MIN, R_CONV_CANALI, R_CONV_BIT, R_CONV_KSPS
                        If notifica = EN_CHANGE Then
                            SelApplicaFiltri()
                        End If
                    Case R_COMBO, R_COMBOMIN, R_CONV_TIPO
                        If notifica = CBN_SELCHANGE Then
                            SelApplicaFiltri()
                        End If
                End Select
                Return 0
            End If
            Select Case id
                Case IDC_SEL_CERCA
                    If notifica = EN_CHANGE Then
                        SelApplicaFiltri()
                    End If
                Case IDC_SEL_GRUPPI
                    If notifica = LBN_SELCHANGE Then
                        selGruppoVisto = SendMessage(GetDlgItem(hWin, IDC_SEL_GRUPPI), LB_GETCURSEL, 0, 0)
                        SelDisponiFiltri()
                    End If
                Case IDC_SEL_AZZERA
                    SelAzzeraFiltri()
                Case IDC_SEL_V_FOTO
                    SelImpostaVista(0)
                Case IDC_SEL_V_PIN
                    SelImpostaVista(1)
                Case IDC_SEL_V_SCHEMA
                    SelImpostaVista(2)
                Case IDC_SEL_V_DATI
                    SelImpostaVista(3)
                Case IDC_SEL_TAB_PREC
                    If selTabPagina > 0 Then
                        selTabPagina -= 1
                        InvalidateRect(hSelDett, NULL, TRUE)
                    End If
                Case IDC_SEL_TAB_SUCC
                    If selTabPagina < selTabPagine - 1 Then
                        selTabPagina += 1
                        InvalidateRect(hSelDett, NULL, TRUE)
                    End If
                Case IDC_SEL_PDF_PIN
                    Dim f As String = SelFileScheda(selScelta, "pratico_pdf")
                    If f <> "" Then
                        ShellExecute(hWin, "open", StrPtr(f), NULL, NULL, SW_SHOWNORMAL)
                    End If
                Case IDC_SEL_PDF_SCHEMA
                    Dim f As String = SelFileScheda(selScelta, "schema")
                    If f <> "" Then
                        ShellExecute(hWin, "open", StrPtr(f), NULL, NULL, SW_SHOWNORMAL)
                    End If
                Case IDC_SEL_DATASHEET
                    Dim u As String = SelTesto(selScelta, "datasheet")
                    If u <> "" Then
                        ShellExecute(hWin, "open", StrPtr(u), NULL, NULL, SW_SHOWNORMAL)
                    End If
                Case IDC_SEL_CREA_PDF
                    If selScelta >= 0 Then
                        SelCreaPdf(hWin, selScelta)
                    End If
                Case IDC_SEL_MODIFICA
                    If selScelta >= 0 Then
                        If SelApriEditor(hWin, selScelta, False) Then
                            SelRicarica()
                            SelApplicaFiltri()
                            SelMostraScheda(selScelta, True)
                        End If
                    End If
                Case IDC_SEL_NUOVA
                    If SelApriEditor(hWin, selScelta, True) Then
                        SelRicarica()
                        SelApplicaFiltri()
                        SelMostraScheda(selScelta, True)
                    End If
                Case IDC_SEL_CREA
                    Dim t As Long = SendMessage(GetDlgItem(hWin, IDC_SEL_TIPO), CB_GETCURSEL, 0, 0)
                    If selScelta >= 0 AndAlso t >= 0 AndAlso t < selTipiN Then
                        Dim p As Long = InStr(selTipiCod(t), "|")
                        selRisTipo = Left(selTipiCod(t), p - 1)
                        selRisCodice = Mid(selTipiCod(t), p + 1)
                        selRisScheda = selScelta
                        selUsa = False
                        selEsito = True
                        DestroyWindow(hWin)
                    End If
                Case IDC_SEL_USA
                    If selScelta >= 0 Then
                        selRisScheda = selScelta
                        selUsa = True
                        selEsito = True
                        DestroyWindow(hWin)
                    End If
                Case IDC_SEL_CHIUDI, IDCANCEL
                    DestroyWindow(hWin)
            End Select
            Return 0

        Case WM_MEASUREITEM
            Dim mis As MEASUREITEMSTRUCT Ptr = Cast(MEASUREITEMSTRUCT Ptr, lParam)
            If mis->CtlID = IDC_SEL_GRUPPI Then
                mis->itemHeight = SEL_VOCE_GRUPPO
            End If
            Return TRUE

        Case WM_DRAWITEM
            Dim dis As DRAWITEMSTRUCT Ptr = Cast(DRAWITEMSTRUCT Ptr, lParam)
            If dis->CtlID = IDC_SEL_GRUPPI Then
                SelDisegnaVoceGruppo(dis)
            End If
            Return TRUE

        Case WM_CLOSE
            DestroyWindow(hWin)
            Return 0

        Case WM_DESTROY
            hSel = NULL
            hSelDett = NULL
            hSelGriglia = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Declare Function WndProcSelEditor(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
Declare Function WndProcSelPulsante(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
Declare Function WndProcSelCampo(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT

Sub SelRegistraClassi()
    If selClassiFatte Then
        Exit Sub
    End If
    selClassiFatte = True
    Dim wc As WNDCLASSEX
    wc.cbSize = SizeOf(WNDCLASSEX)
    wc.style = CS_HREDRAW Or CS_VREDRAW
    wc.lpfnWndProc = @WndProcSelettore
    wc.hInstance = hIst
    wc.hCursor = LoadCursor(NULL, IDC_ARROW)
    wc.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
    wc.lpszClassName = @selClasseFin
    RegisterClassEx(@wc)
    wc.style = CS_DBLCLKS
    wc.lpfnWndProc = @WndProcSelGriglia
    wc.hCursor = LoadCursor(NULL, IDC_HAND)
    wc.hbrBackground = NULL
    wc.lpszClassName = @selClasseGriglia
    RegisterClassEx(@wc)
    wc.style = 0
    wc.lpfnWndProc = @WndProcSelDett
    wc.lpszClassName = @selClasseDett
    RegisterClassEx(@wc)
    wc.style = CS_HREDRAW Or CS_VREDRAW
    wc.lpfnWndProc = @WndProcSelEditor
    wc.hCursor = LoadCursor(NULL, IDC_ARROW)
    wc.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
    wc.lpszClassName = @selClasseEditor
    RegisterClassEx(@wc)
    wc.lpfnWndProc = @WndProcSelCampo
    wc.lpszClassName = @selClasseCampo
    RegisterClassEx(@wc)
    wc.style = 0
    wc.lpfnWndProc = @WndProcSelPulsante
    wc.hCursor = LoadCursor(NULL, IDC_HAND)
    wc.hbrBackground = NULL
    wc.lpszClassName = @selClassePuls
    RegisterClassEx(@wc)
    wc.style = CS_DBLCLKS
    wc.lpfnWndProc = @WndProcSelRecenti
    wc.hCursor = LoadCursor(NULL, IDC_HAND)
    wc.hbrBackground = NULL
    wc.lpszClassName = @selClasseRecenti
    RegisterClassEx(@wc)
    selFontTitolo = CreateFont(-20, 0, 0, 0, FW_SEMIBOLD, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
    selFontGrassetto = CreateFont(-13, 0, 0, 0, FW_SEMIBOLD, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
    selFontPiccolo = CreateFont(-11, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
End Sub

Sub SelCicloModale(ByVal proprietario As HWND, ByRef finestra As HWND)
    EnableWindow(proprietario, FALSE)
    ShowWindow(finestra, SW_SHOW)
    Dim m As MSG
    Do While finestra <> NULL
        Dim r As Long = GetMessage(@m, NULL, 0, 0)
        If r = 0 Then
            PostQuitMessage(m.wParam)
            Exit Do
        End If
        If r = -1 Then
            Exit Do
        End If
        If IsDialogMessage(finestra, @m) = 0 Then
            TranslateMessage(@m)
            DispatchMessage(@m)
        End If
    Loop
    EnableWindow(proprietario, TRUE)
    SetForegroundWindow(proprietario)
    hGenitoreControlli = proprietario
End Sub

Function SelCreaFinestra(ByVal proprietario As HWND, ByRef classe As ZString, ByRef titolo As String, ByVal w As Long, ByVal h As Long) As HWND
    Dim stile As DWORD = WS_POPUP Or WS_CAPTION Or WS_SYSMENU
    Dim stileEx As DWORD = WS_EX_DLGMODALFRAME Or WS_EX_CONTROLPARENT
    Dim rc As RECT
    rc.right = w
    rc.bottom = h
    AdjustWindowRectEx(@rc, stile, FALSE, stileEx)
    Dim larghezza As Long = rc.right - rc.left
    Dim altezza As Long = rc.bottom - rc.top
    Dim rcP As RECT
    GetWindowRect(proprietario, @rcP)
    Dim x As Long = rcP.left + ((rcP.right - rcP.left) - larghezza) \ 2
    Dim y As Long = rcP.top + ((rcP.bottom - rcP.top) - altezza) \ 2
    If x < 0 Then
        x = 0
    End If
    If y < 0 Then
        y = 0
    End If
    Return CreateWindowEx(stileEx, @classe, StrPtr(titolo), stile, x, y, larghezza, altezza, proprietario, NULL, hIst, NULL)
End Function

Function SelApriBrowser(ByVal proprietario As HWND, ByVal perProgetto As Boolean) As Boolean
    SelRegistraClassi()
    If selCaricato = False OrElse selSN = 0 Then
        SelRicarica()
        selScelta = -1
    End If
    If selSN = 0 Then
        Dim t As String = TX("sel.db_vuoto", "Il database delle schede è vuoto o manca:") & NL() & SelCartellaBase()
        If selErrori <> "" Then
            t &= NL() & NL() & selErrori
        End If
        MessaggioVoce(proprietario, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    selPerProgetto = perProgetto
    selModo = IIf(perProgetto, IIf(selModoRichiesto = 2, 2, 1), 0)
    selModoRichiesto = 0
    selEsito = False
    selUsa = False
    hSel = SelCreaFinestra(proprietario, selClasseFin, TX("sel.titolo", "Schede e microcontrollori"), SEL_W, SEL_H)
    If hSel = NULL Then
        Return False
    End If
    AssicuraVisibile(hSel)
    SelCicloModale(proprietario, hSel)
    Return selEsito
End Function

Sub SelSfogliaPerProgetto()
    If SelApriBrowser(hProgetto, True) = False Then
        Exit Sub
    End If
    SelApplicaScelta(True)
End Sub

Sub SelApplicaScelta(ByVal conferma As Boolean)
    Dim idTipo As Long
    Dim codice As String
    Dim parti() As String
    Dim np As Long = DividiCampi(selRisCodice, "|", parti())
    Select Case selRisTipo
        Case "arduino"
            idTipo = IDC_P_TIPO_ARDUINO
            codice = selRisCodice
        Case "pico"
            idTipo = IDC_P_TIPO_PICO
            codice = "pico:" & selRisCodice
        Case "mmb"
            idTipo = IDC_P_TIPO_MMB
            codice = "mmb:" & selRisCodice
        Case "avr"
            idTipo = IDC_P_TIPO_AVR
            codice = "avr:" & selRisCodice
        Case "stm"
            idTipo = IDC_P_TIPO_STM
            StmCaricaDati()
            Dim pnum As String = parti(0)
            Dim mcu As String
            For k As Long = 0 To sbN - 1
                If UCase(sbR(k).pnum) = pnum Then
                    mcu = sbR(k).mcu
                    Exit For
                End If
            Next
            If mcu = "" AndAlso np > 1 Then
                For k As Long = 0 To smN - 1
                    If Left(UCase(smR(k).nome), Len(parti(1))) = parti(1) Then
                        mcu = smR(k).nome
                        Exit For
                    End If
                Next
            End If
            ScriviIni("STM32", "astrazione", "nativo")
            If mcu <> "" Then
                ScriviIni("STM32", "mcu", mcu)
                ScriviIni("STM32", "scheda", IIf(StmTrovaMcu(mcu) >= 0, pnum, ""))
            End If
        Case "tn"
            idTipo = IDC_P_TIPO_TN
            ScriviIni("Teensy", "scheda", selRisCodice)
            If Left(LCase(selRisCodice), 7) <> "teensy4" AndAlso LCase(selRisCodice) <> "teensymm" Then
                ScriviIni("Teensy", "astrazione", "arduino")
            End If
        Case Else
            Exit Sub
    End Select
    Dim tipi(0 To 6) As Long = {IDC_P_TIPO_ARDUINO, IDC_P_TIPO_PICO, IDC_P_TIPO_MMB, IDC_P_TIPO_AVR, IDC_P_TIPO_PIC, IDC_P_TIPO_STM, IDC_P_TIPO_TN}
    For k As Long = 0 To 6
        CheckDlgButton(hProgetto, tipi(k), IIf(tipi(k) = idTipo, BST_CHECKED, BST_UNCHECKED))
    Next
    AggiornaInfoProgetto()
    RiempiSchedeNuovo()
    Dim nomeScheda As String = SelNomeScheda(selRisScheda)
    If codice <> "" Then
        Dim trovato As Long = -1
        For k As Long = 0 To pSchedeN - 1
            If LCase(pSchedeCodice(k)) = LCase(codice) Then
                trovato = k
                Exit For
            End If
        Next
        If trovato < 0 Then
            Dim t As String
            If selRisTipo = "arduino" Then
                t = TX("sel.manca_pacchetto", "arduino-cli non ha ancora il pacchetto per questa scheda:") & NL() & _
                    nomeScheda & "  (" & SJTestoDi(selSNodo(selRisScheda), "pacchetto") & ")" & NL() & NL() & _
                    TX("sel.installa_pacchetto", "Installa il pacchetto con Setup > Hardware > Gestore schede, poi scegli di nuovo la scheda.")
            ElseIf selRisTipo = "avr" Then
                t = TX("sel.manca_avr", "Il compilatore AVR non conosce questo microcontrollore, oppure non è installato:") & NL() & SelNomeMicro(selRisScheda)
            Else
                t = TX("sel.manca_voce", "Questa scheda non è nell'elenco del tipo di progetto scelto:") & NL() & nomeScheda
            End If
            MessaggioVoce(hProgetto, StrPtr(t), StrPtr(pTitolo), MB_ICONINFORMATION)
            Exit Sub
        End If
        SendMessage(GetDlgItem(hProgetto, IDC_P_SCHEDA), CB_SETCURSEL, trovato, 0)
        If selRisTipo = "mmb" Then
            RiempiVersioniMmb(GetDlgItem(hProgetto, IDC_P_VERSIONE), trovato)
        End If
    End If
    If TestoControllo(hProgetto, IDC_P_NOME) = "" Then
        Dim t As String = TX("sel.scrivi_nome", "Scheda scelta:") & " " & nomeScheda & NL() & NL() & _
                          TX("msg.scrivi_il_nome_del_progetto", "Scrivi il nome del progetto.")
        MessaggioVoce(hProgetto, StrPtr(t), StrPtr(pTitolo), MB_ICONINFORMATION)
        SetFocus(GetDlgItem(hProgetto, IDC_P_NOME))
        Exit Sub
    End If
    If conferma = False Then
        SetFocus(GetDlgItem(hProgetto, IDC_P_NOME))
        SendMessage(GetDlgItem(hProgetto, IDC_P_NOME), EM_SETSEL, 0, -1)
        Exit Sub
    End If
    ConfermaProgetto()
End Sub

Dim Shared selInSospeso As Boolean

Function SelCodiceProgettoAperto(ByVal b As Long, ByRef cod As String) As Boolean
    cod = ""
    If b < 0 Then
        Return False
    End If
    Select Case tipoProgettoAttuale
        Case 1
            If SchedaTeensyArduino() Then
                Return False
            End If
            cod = SJTestoDi(selSNodo(b), "fqbn")
        Case 2
            Dim ip As Long = SelIndicePico(selSId(b), False)
            If ip >= 0 Then
                cod = Str(ip)
            End If
        Case 3
            Dim im As Long = SelIndicePico(selSId(b), True)
            If im >= 0 Then
                cod = Str(im)
            End If
        Case 4
            If selSMicro(b) >= 0 AndAlso Left(SJTestoDi(selMNodo(selSMicro(b)), "core"), 3) = "AVR" Then
                cod = LCase(selMId(selSMicro(b)))
            End If
        Case 7
            Dim tn As String = SJTestoDi(selSNodo(b), "teensy")
            If tn <> "" AndAlso TnIndice(tn) >= 0 Then
                If TnNativa(TnIndice(tn)) Then
                    cod = tn
                End If
            End If
    End Select
    cod = Trim(cod)
    Return CBool(cod <> "")
End Function

Sub SelAggiornaUsa(ByVal b As Long)
    If selModo <> 2 OrElse hSel = NULL Then
        Exit Sub
    End If
    Dim cod As String
    Dim ok As Boolean = SelCodiceProgettoAperto(b, cod)
    EnableWindow(GetDlgItem(hSel, IDC_SEL_USA), IIf(ok, TRUE, FALSE))
    Dim t As String
    If b < 0 Then
        t = TX("sel.tipo_nuovo", "Tipo del nuovo progetto:")
    ElseIf ok Then
        t = TX("sel.usa_ok", "Usa per questo progetto: cambia solo la scheda, il progetto resta com'è.") & NL() & _
            TX("sel.tipo_nuovo", "Tipo del nuovo progetto:")
    Else
        t = TX("sel.usa_no", "Questa scheda richiede un altro tipo di progetto: si può solo creare un nuovo progetto.") & NL() & _
            TX("sel.tipo_nuovo", "Tipo del nuovo progetto:")
    End If
    SetWindowText(GetDlgItem(hSel, IDC_SEL_ET_TIPO), StrPtr(t))
End Sub

Function SelSchedaDelProgetto() As Long
    For b As Long = 0 To selSN - 1
        Select Case tipoProgettoAttuale
            Case 1
                Dim fq As String = LCase(SJTestoDi(selSNodo(b), "fqbn"))
                Dim attuale As String = LCase(schedaFqbn)
                Dim parti() As String
                If DividiCampi(attuale, ":", parti()) >= 3 Then
                    attuale = parti(0) & ":" & parti(1) & ":" & parti(2)
                End If
                If fq <> "" AndAlso fq = attuale Then
                    Return b
                End If
            Case 2
                If SelIndicePico(selSId(b), False) = picoScheda Then
                    Return b
                End If
            Case 3
                If SelIndicePico(selSId(b), True) = mmbScheda Then
                    Return b
                End If
            Case 4
                If selSMicro(b) >= 0 AndAlso LCase(selMId(selSMicro(b))) = LCase(avrMcu) Then
                    Return b
                End If
            Case 7
                If LCase(SJTestoDi(selSNodo(b), "teensy")) = LCase(tnScheda) Then
                    Return b
                End If
        End Select
    Next
    Return -1
End Function

Sub SelUsaPerProgetto()
    Dim b As Long = selRisScheda
    Dim cod As String
    If SelCodiceProgettoAperto(b, cod) = False Then
        Exit Sub
    End If
    Select Case tipoProgettoAttuale
        Case 1
            schedaFqbn = cod
            schedaNome = SelNomeScheda(b)
            If SchedaConArch(cod) Then
                schedaNome = NomeSchedaArch(schedaNome, CBool(TnOpzioneFqbn(cod, "arch") = "riscv"))
            End If
        Case 2
            picoScheda = ValInt(cod)
        Case 3
            mmbScheda = ValInt(cod)
        Case 4
            avrMcu = cod
            Dim mhz As Double = Val(SJTestoDi(selSNodo(b), "clock"))
            If mhz > 0 Then
                avrFcpu = Str(CLngInt(mhz * 1000000))
            End If
            ScriviConfigAvr()
        Case 7
            tnScheda = cod
            ScriviConfigTeensy(CartellaProgetto())
    End Select
    SalvaImpostazioni()
    AggiornaInfoScheda()
    Dim t As String = TX("sel.scheda_cambiata", "Scheda del progetto:") & " " & SelNomeScheda(b)
    ScriviStato(t)
End Sub

Sub SelSfogliaDalMenu()
    SelRegistraClassi()
    If selCaricato = False Then
        SelRicarica()
    End If
    Dim b As Long = SelSchedaDelProgetto()
    If b >= 0 Then
        selScelta = b
    End If
    selModoRichiesto = 2
    If SelApriBrowser(hFinestra, True) = False Then
        Exit Sub
    End If
    If selUsa Then
        SelUsaPerProgetto()
        Exit Sub
    End If
    selInSospeso = True
    ComandoNuovo()
    selInSospeso = False
End Sub

Sub SelDaInizio()
    If SelApriBrowser(hFinestra, True) = False Then
        Exit Sub
    End If
    selInSospeso = True
    ComandoNuovo()
    selInSospeso = False
End Sub

Sub SelDopoCreazioneProgetto(ByVal hWin As HWND)
    If selInSospeso Then
        selInSospeso = False
        PostMessage(hWin, WM_SEL_APPLICA, 0, 0)
    End If
End Sub

Dim Shared selPulsPremuto As Boolean
Dim Shared selPulsDentro As Boolean

Sub SelDisegnaChip(ByVal dc As HDC, ByVal cx As Long, ByVal cy As Long, ByVal fondo As COLORREF, ByRef etichetta As String = "MCU")
    Dim lb As Long = 72
    Dim hb As Long = 40
    Dim x0 As Long = cx - lb \ 2
    Dim y0 As Long = cy - hb \ 2
    Dim penna As HPEN = CreatePen(PS_SOLID, 1, Colore(70, 70, 70))
    Dim pennaV As HGDIOBJ = SelectObject(dc, penna)
    Dim argento As HBRUSH = CreateSolidBrush(Colore(200, 200, 205))
    Dim pennelloV As HGDIOBJ = SelectObject(dc, argento)
    For k As Long = 0 To 6
        Dim px As Long = x0 + 7 + k * 9
        Rectangle(dc, px, y0 - 9, px + 5, y0 + 1)
        Rectangle(dc, px, y0 + hb - 1, px + 5, y0 + hb + 9)
    Next
    Dim nero As HBRUSH = CreateSolidBrush(Colore(38, 38, 42))
    SelectObject(dc, nero)
    RoundRect(dc, x0, y0, x0 + lb, y0 + hb, 5, 5)
    Dim tacca As HBRUSH = CreateSolidBrush(fondo)
    SelectObject(dc, tacca)
    Ellipse(dc, x0 - 7, cy - 7, x0 + 7, cy + 7)
    Dim punto As HBRUSH = CreateSolidBrush(Colore(150, 150, 155))
    SelectObject(dc, punto)
    Ellipse(dc, x0 + 6, y0 + hb - 11, x0 + 12, y0 + hb - 5)
    SelectObject(dc, pennelloV)
    SelectObject(dc, pennaV)
    DeleteObject(penna)
    DeleteObject(argento)
    DeleteObject(nero)
    DeleteObject(tacca)
    DeleteObject(punto)
    Dim r As RECT
    r.left = x0 + 10
    r.top = y0
    r.right = x0 + lb
    r.bottom = y0 + hb
    SetBkMode(dc, TRANSPARENT)
    SetTextColor(dc, Colore(225, 225, 225))
    Dim fV As HGDIOBJ = SelectObject(dc, selFontGrassetto)
    DrawText(dc, StrPtr(etichetta), -1, @r, DT_CENTER Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX Or DT_END_ELLIPSIS)
    SelectObject(dc, fV)
End Sub

Function WndProcSelPulsante(ByVal hWin As HWND, ByVal msg As UINT, _
                            ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dc As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim fondo As COLORREF = IIf(selPulsPremuto AndAlso selPulsDentro, Colore(200, 218, 244), Colore(230, 239, 252))
            Dim pb As HBRUSH = CreateSolidBrush(fondo)
            Dim pn As HPEN = CreatePen(PS_SOLID, IIf(GetFocus() = hWin, 2, 1), Colore(60, 100, 165))
            Dim vb As HGDIOBJ = SelectObject(dc, pb)
            Dim vp As HGDIOBJ = SelectObject(dc, pn)
            RoundRect(dc, rc.left + 1, rc.top + 1, rc.right - 1, rc.bottom - 1, 10, 10)
            SelectObject(dc, vb)
            SelectObject(dc, vp)
            DeleteObject(pb)
            DeleteObject(pn)
            SelDisegnaChip(dc, 70, (rc.bottom - rc.top) \ 2, fondo)
            SetBkMode(dc, TRANSPARENT)
            SetTextColor(dc, Colore(25, 45, 85))
            Dim rt As RECT
            rt.left = 134
            rt.right = rc.right - 12
            rt.top = rc.top + 14
            rt.bottom = rc.top + 44
            Dim fV As HGDIOBJ = SelectObject(dc, selFontTitolo)
            Dim titolo As String = TX("sel.inizio_pulsante", "Sfoglia schede e microcontrollori")
            DrawText(dc, StrPtr(titolo), -1, @rt, DT_LEFT Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX Or DT_END_ELLIPSIS)
            SelectObject(dc, hFontUI)
            SetTextColor(dc, Colore(60, 70, 90))
            rt.top = rc.top + 46
            rt.bottom = rc.bottom - 8
            Dim sotto As String = TX("sel.inizio_sotto", "Scegli prima la scheda: ricerca per caratteristiche, foto, piedinatura e schema")
            DrawText(dc, StrPtr(sotto), -1, @rt, DT_LEFT Or DT_TOP Or DT_WORDBREAK Or DT_NOPREFIX)
            SelectObject(dc, fV)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_ERASEBKGND
            Return 1
        Case WM_LBUTTONDOWN
            SetFocus(hWin)
            SetCapture(hWin)
            selPulsPremuto = True
            selPulsDentro = True
            InvalidateRect(hWin, NULL, FALSE)
            Return 0
        Case WM_MOUSEMOVE
            If selPulsPremuto Then
                Dim rc As RECT
                GetClientRect(hWin, @rc)
                Dim mx As Long = CShort(LOWORD(lParam))
                Dim my As Long = CShort(HIWORD(lParam))
                Dim dentro As Boolean = CBool(mx >= 0 AndAlso mx < rc.right AndAlso my >= 0 AndAlso my < rc.bottom)
                If dentro <> selPulsDentro Then
                    selPulsDentro = dentro
                    InvalidateRect(hWin, NULL, FALSE)
                End If
            End If
            Return 0
        Case WM_LBUTTONUP
            If selPulsPremuto Then
                ReleaseCapture()
                selPulsPremuto = False
                InvalidateRect(hWin, NULL, FALSE)
                If selPulsDentro Then
                    PostMessage(GetParent(hWin), WM_COMMAND, MAKEWPARAM(IDC_IN_SCHEDE, BN_CLICKED), Cast(LPARAM, hWin))
                End If
            End If
            Return 0
        Case WM_KEYDOWN
            If wParam = VK_RETURN OrElse wParam = VK_SPACE Then
                PostMessage(GetParent(hWin), WM_COMMAND, MAKEWPARAM(IDC_IN_SCHEDE, BN_CLICKED), Cast(LPARAM, hWin))
                Return 0
            End If
        Case WM_GETDLGCODE
            Return DLGC_WANTALLKEYS
        Case WM_SETFOCUS, WM_KILLFOCUS
            InvalidateRect(hWin, NULL, FALSE)
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function SelSchedaRecente(ByRef nome As String, ByRef codice As String) As Long
    Dim cod As String = LCase(codice)
    Dim k As Long = 0
    Dim p As Long = 0
    For q As Long = 1 To 3
        p = InStr(p + 1, cod, ":")
        If p = 0 Then
            Exit For
        End If
        If q = 3 Then
            cod = Left(cod, p - 1)
        End If
    Next
    If cod <> "" Then
        For b As Long = 0 To selSN - 1
            If LCase(SJTestoDi(selSNodo(b), "fqbn")) = cod Then
                Return b
            End If
        Next
    End If
    Dim n As String = LCase(Trim(nome))
    If n = "" Then
        Return -1
    End If
    For b As Long = 0 To selSN - 1
        If LCase(SelNomeScheda(b)) = n Then
            Return b
        End If
    Next
    Return -1
End Function

Sub SelRecentiLibera()
    For k As Long = 0 To selRecN - 1
        If selRecImg(k) <> NULL Then
            DeleteObject(selRecImg(k))
            selRecImg(k) = NULL
        End If
    Next
    selRecN = 0
End Sub

Sub SelRecentiPrepara(percorsi() As String, schede() As String, codici() As String, ByVal n As Long)
    SelRecentiLibera()
    SelRegistraClassi()
    If selCaricato = False Then
        SelCaricaDatabase()
    End If
    selRecN = n
    selRecSel = 0
    selRecSopra = -1
    If n <= 0 Then
        Exit Sub
    End If
    ReDim selRecPercorso(0 To n - 1)
    ReDim selRecNome(0 To n - 1)
    ReDim selRecCartella(0 To n - 1)
    ReDim selRecEtichetta(0 To n - 1)
    ReDim selRecImg(0 To n - 1)
    For k As Long = 0 To n - 1
        selRecPercorso(k) = percorsi(k)
        Dim f As String = SoloNomeFile(percorsi(k))
        Dim pp As Long = InStrRev(f, ".")
        If pp > 1 Then
            f = Left(f, pp - 1)
        End If
        selRecNome(k) = f
        selRecCartella(k) = CartellaDelFile(percorsi(k))
        selRecEtichetta(k) = schede(k)
        selRecImg(k) = NULL
        Dim b As Long = SelSchedaRecente(schede(k), codici(k))
        If b >= 0 Then
            Dim foto As String = SelFileScheda(b, "foto")
            If foto = "" Then
                foto = SelFileScheda(b, "pratico")
            End If
            If foto <> "" Then
                selRecImg(k) = SelCaricaRidotta(foto, SEL_REC_W - 20, 104)
            End If
        End If
    Next
End Sub

Function SelRecentiAltezza(ByVal n As Long) As Long
    If n <= 0 Then
        Return 0
    End If
    Dim righe As Long = (n + SEL_REC_COL - 1) \ SEL_REC_COL
    Return righe * SEL_REC_H + (righe - 1) * SEL_REC_GAP + 2
End Function

Function SelRecentiCrea(ByVal genitore As HWND, ByVal x As Long, ByVal y As Long) As HWND
    SelRegistraClassi()
    Dim w As Long = SEL_REC_COL * SEL_REC_W + (SEL_REC_COL - 1) * SEL_REC_GAP
    Return CreateWindowEx(0, @selClasseRecenti, NULL, WS_CHILD Or WS_VISIBLE Or WS_TABSTOP, x, y, w, SelRecentiAltezza(selRecN), _
                          genitore, Cast(HMENU, IDC_IN_RECENTI), hIst, NULL)
End Function

Function SelRecentiIndice(ByVal mx As Long, ByVal my As Long) As Long
    Dim c As Long = mx \ (SEL_REC_W + SEL_REC_GAP)
    Dim r As Long = my \ (SEL_REC_H + SEL_REC_GAP)
    If c < 0 OrElse c >= SEL_REC_COL OrElse r < 0 Then
        Return -1
    End If
    If mx - c * (SEL_REC_W + SEL_REC_GAP) >= SEL_REC_W OrElse my - r * (SEL_REC_H + SEL_REC_GAP) >= SEL_REC_H Then
        Return -1
    End If
    Dim k As Long = r * SEL_REC_COL + c
    If k >= selRecN Then
        Return -1
    End If
    Return k
End Function

Sub SelRecentiApri(ByVal hWin As HWND, ByVal k As Long)
    If k >= 0 AndAlso k < selRecN Then
        PostMessage(GetParent(hWin), WM_COMMAND, MAKEWPARAM(IDC_IN_RECENTI, SEL_REC_APRI), Cast(LPARAM, k))
    End If
End Sub

Sub SelRecentiDisegna(ByVal hWin As HWND, ByVal dc As HDC)
    Dim rc As RECT
    GetClientRect(hWin, @rc)
    Dim fondo As HBRUSH = GetSysColorBrush(COLOR_BTNFACE)
    FillRect(dc, @rc, fondo)
    Dim fuoco As Boolean = CBool(GetFocus() = hWin)
    SetBkMode(dc, TRANSPARENT)
    For k As Long = 0 To selRecN - 1
        Dim x As Long = (k Mod SEL_REC_COL) * (SEL_REC_W + SEL_REC_GAP)
        Dim y As Long = (k \ SEL_REC_COL) * (SEL_REC_H + SEL_REC_GAP)
        Dim scelto As Boolean = CBool(k = selRecSel)
        Dim tinta As COLORREF = IIf(scelto, Colore(214, 228, 248), IIf(k = selRecSopra, Colore(236, 242, 251), Colore(255, 255, 255)))
        Dim pb As HBRUSH = CreateSolidBrush(tinta)
        Dim pn As HPEN = CreatePen(PS_SOLID, IIf(scelto AndAlso fuoco, 2, 1), IIf(scelto, Colore(60, 100, 165), Colore(180, 186, 196)))
        Dim vb As HGDIOBJ = SelectObject(dc, pb)
        Dim vp As HGDIOBJ = SelectObject(dc, pn)
        RoundRect(dc, x + 1, y + 1, x + SEL_REC_W - 1, y + SEL_REC_H - 1, 10, 10)
        SelectObject(dc, vb)
        SelectObject(dc, vp)
        DeleteObject(pb)
        DeleteObject(pn)
        Dim rt As RECT
        rt.left = x + 10
        rt.right = x + SEL_REC_W - 10
        rt.top = y + 6
        rt.bottom = y + 28
        Dim fV As HGDIOBJ = SelectObject(dc, selFontGrassetto)
        SetTextColor(dc, Colore(25, 45, 85))
        DrawText(dc, StrPtr(selRecNome(k)), -1, @rt, DT_CENTER Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX Or DT_END_ELLIPSIS)
        If selRecImg(k) <> NULL Then
            SelDisegnaCentrata(dc, selRecImg(k), x + 10, y + 30, SEL_REC_W - 20, 104)
        Else
            Dim et As String = selRecEtichetta(k)
            SelDisegnaChip(dc, x + SEL_REC_W \ 2, y + 74, tinta, "MCU")
            If et <> "" Then
                Dim re As RECT
                re.left = x + 10
                re.right = x + SEL_REC_W - 10
                re.top = y + 108
                re.bottom = y + 130
                SelectObject(dc, hFontUI)
                SetTextColor(dc, Colore(60, 70, 90))
                DrawText(dc, StrPtr(et), -1, @re, DT_CENTER Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX Or DT_END_ELLIPSIS)
            End If
        End If
        SelectObject(dc, hFontUI)
        SetTextColor(dc, Colore(90, 96, 108))
        rt.top = y + 136
        rt.bottom = y + SEL_REC_H - 4
        DrawText(dc, StrPtr(selRecCartella(k)), -1, @rt, DT_CENTER Or DT_WORDBREAK Or DT_EDITCONTROL Or DT_NOPREFIX Or DT_END_ELLIPSIS)
        SelectObject(dc, fV)
    Next
End Sub

Function WndProcSelRecenti(ByVal hWin As HWND, ByVal msg As UINT, _
                           ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dcF As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim dcM As HDC = CreateCompatibleDC(dcF)
            Dim bmp As HBITMAP = CreateCompatibleBitmap(dcF, rc.right, rc.bottom)
            Dim vB As HGDIOBJ = SelectObject(dcM, bmp)
            SelRecentiDisegna(hWin, dcM)
            BitBlt(dcF, 0, 0, rc.right, rc.bottom, dcM, 0, 0, SRCCOPY)
            SelectObject(dcM, vB)
            DeleteObject(bmp)
            DeleteDC(dcM)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_ERASEBKGND
            Return 1
        Case WM_MOUSEMOVE
            Dim k As Long = SelRecentiIndice(CShort(LOWORD(lParam)), CShort(HIWORD(lParam)))
            If k <> selRecSopra Then
                selRecSopra = k
                InvalidateRect(hWin, NULL, FALSE)
                Dim tme As TRACKMOUSEEVENT
                tme.cbSize = SizeOf(TRACKMOUSEEVENT)
                tme.dwFlags = TME_LEAVE
                tme.hwndTrack = hWin
                TrackMouseEvent(@tme)
            End If
            Return 0
        Case WM_MOUSELEAVE
            selRecSopra = -1
            InvalidateRect(hWin, NULL, FALSE)
            Return 0
        Case WM_LBUTTONDOWN
            SetFocus(hWin)
            Dim k As Long = SelRecentiIndice(CShort(LOWORD(lParam)), CShort(HIWORD(lParam)))
            If k >= 0 Then
                selRecSel = k
                InvalidateRect(hWin, NULL, FALSE)
            End If
            Return 0
        Case WM_LBUTTONDBLCLK
            Dim k As Long = SelRecentiIndice(CShort(LOWORD(lParam)), CShort(HIWORD(lParam)))
            If k >= 0 Then
                selRecSel = k
                SelRecentiApri(hWin, k)
            End If
            Return 0
        Case WM_KEYDOWN
            Dim nuovo As Long = selRecSel
            Select Case wParam
                Case VK_LEFT
                    nuovo -= 1
                Case VK_RIGHT
                    nuovo += 1
                Case VK_UP
                    nuovo -= SEL_REC_COL
                Case VK_DOWN
                    nuovo += SEL_REC_COL
                Case VK_HOME
                    nuovo = 0
                Case VK_END
                    nuovo = selRecN - 1
                Case VK_RETURN, VK_SPACE
                    SelRecentiApri(hWin, selRecSel)
                    Return 0
                Case Else
                    Return DefWindowProc(hWin, msg, wParam, lParam)
            End Select
            If nuovo >= 0 AndAlso nuovo < selRecN AndAlso nuovo <> selRecSel Then
                selRecSel = nuovo
                InvalidateRect(hWin, NULL, FALSE)
            End If
            Return 0
        Case WM_GETDLGCODE
            If lParam <> 0 Then
                Dim pm As MSG Ptr = Cast(MSG Ptr, lParam)
                If pm->message = WM_KEYDOWN AndAlso pm->wParam = VK_RETURN Then
                    Return DLGC_WANTMESSAGE
                End If
            End If
            Return DLGC_WANTARROWS Or DLGC_WANTCHARS
        Case WM_SETFOCUS, WM_KILLFOCUS
            InvalidateRect(hWin, NULL, FALSE)
            Return 0
        Case WM_DESTROY
            SelRecentiLibera()
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function SelCreaPulsanteInizio(ByVal genitore As HWND, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long) As HWND
    SelRegistraClassi()
    Return CreateWindowEx(0, @selClassePuls, NULL, WS_CHILD Or WS_VISIBLE Or WS_TABSTOP, x, y, w, h, _
                          genitore, Cast(HMENU, IDC_IN_SCHEDE), hIst, NULL)
End Function

Dim Shared selPdfOggetti() As String
Dim Shared selPdfN As Long
Dim Shared selPdfPagine() As Long
Dim Shared selPdfPagineN As Long
Dim Shared selPdfFlusso As String
Dim Shared selPdfImmagini As String
Dim Shared selPdfY As Double

Function SelPdfNuovoOggetto() As Long
    selPdfN += 1
    ReDim Preserve selPdfOggetti(0 To selPdfN)
    Return selPdfN
End Function

Function SelPdfNum(ByVal v As Double) As String
    Dim t As String = LTrim(Str(CLng(v * 100) / 100))
    Return t
End Function

Function SelPdfTesto(ByRef s As String) As String
    Dim r As String = "("
    For i As Long = 0 To Len(s) - 1
        Dim c As UByte = s[i]
        Select Case c
            Case 40, 41, 92
                r &= "\" & Chr(c)
            Case 13, 10, 9
                r &= " "
            Case Else
                r &= Chr(c)
        End Select
    Next
    Return r & ")"
End Function

Function SelPdfLarghezza(ByRef s As String, ByVal corpo As Double, ByVal grassetto As Boolean) As Double
    Dim w As Double = 0
    For i As Long = 0 To Len(s) - 1
        Dim c As UByte = s[i]
        Select Case c
            Case 32, 105, 106, 108, 73, 39, 44, 46, 58, 59, 33, 124
                w += 0.28
            Case 102, 116, 114, 40, 41, 91, 93, 45
                w += 0.34
            Case 109, 119, 77, 87
                w += 0.83
            Case 65 To 90
                w += 0.67
            Case 48 To 57
                w += 0.556
            Case Else
                w += 0.53
        End Select
    Next
    Return w * corpo * IIf(grassetto, 1.06, 1)
End Function

Function SelPdfRighe(ByRef s As String, ByVal corpo As Double, ByVal grassetto As Boolean, ByVal larghezza As Double, righe() As String) As Long
    Dim n As Long = 0
    Dim paragrafi() As String
    Dim np As Long = DividiRighe(s, paragrafi())
    For p As Long = 0 To np - 1
        Dim paroleT() As String
        Dim nw As Long = DividiCampi(paragrafi(p), " ", paroleT())
        Dim riga As String = ""
        For k As Long = 0 To nw - 1
            Dim prova As String = IIf(riga = "", paroleT(k), riga & " " & paroleT(k))
            If SelPdfLarghezza(prova, corpo, grassetto) > larghezza AndAlso riga <> "" Then
                ReDim Preserve righe(0 To n)
                righe(n) = riga
                n += 1
                riga = paroleT(k)
            Else
                riga = prova
            End If
        Next
        ReDim Preserve righe(0 To n)
        righe(n) = riga
        n += 1
    Next
    Return n
End Function

Sub SelPdfScrivi(ByVal x As Double, ByVal y As Double, ByRef s As String, ByVal corpo As Double, ByVal grassetto As Boolean)
    selPdfFlusso &= "BT /" & IIf(grassetto, "F2", "F1") & " " & SelPdfNum(corpo) & " Tf " & SelPdfNum(x) & " " & SelPdfNum(y) & " Td " & SelPdfTesto(s) & " Tj ET" & Chr(10)
End Sub

Sub SelPdfChiudiPagina()
    If selPdfFlusso = "" Then
        Exit Sub
    End If
    selPdfFlusso &= "0.45 g" & Chr(10)
    SelPdfScrivi(40, 22, "Ratio Development System", 7, False)
    selPdfFlusso &= "0 g" & Chr(10)
    Dim cont As Long = SelPdfNuovoOggetto()
    selPdfOggetti(cont) = "<< /Length " & Len(selPdfFlusso) & " >>" & Chr(10) & "stream" & Chr(10) & selPdfFlusso & Chr(10) & "endstream"
    Dim pag As Long = SelPdfNuovoOggetto()
    selPdfOggetti(pag) = "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 595 842] /Contents " & cont & " 0 R " & _
                      "/Resources << /Font << /F1 3 0 R /F2 4 0 R >> /XObject << " & selPdfImmagini & ">> >> >>"
    ReDim Preserve selPdfPagine(0 To selPdfPagineN)
    selPdfPagine(selPdfPagineN) = pag
    selPdfPagineN += 1
    selPdfFlusso = ""
    selPdfImmagini = ""
End Sub

Sub SelPdfNuovaPagina()
    SelPdfChiudiPagina()
    selPdfFlusso = "0 g" & Chr(10)
    selPdfY = 800
End Sub

Sub SelPdfImmagine(ByRef percorso As String, ByVal w As Double, ByVal h As Double)
    Dim hbm As HBITMAP = SelCaricaBitmap(percorso)
    If hbm = NULL Then
        Exit Sub
    End If
    Dim bw As Long
    Dim bh As Long
    SelDimensioni(hbm, bw, bh)
    If bw <= 0 OrElse bh <= 0 Then
        DeleteObject(hbm)
        Exit Sub
    End If
    Dim dw As Double = w
    Dim dh As Double = bh * w / bw
    If dh > h Then
        dh = h
        dw = bw * h / bh
    End If
    Dim pw As Long = CLng(dw * 150 / 72)
    If pw > bw Then
        pw = bw
    End If
    Dim ph As Long = CLng(CDbl(bh) * pw / bw)
    If ph < 1 Then
        ph = 1
    End If
    Dim px As String = SelPixelRgb(hbm, pw, ph)
    DeleteObject(hbm)
    If px = "" Then
        Exit Sub
    End If
    Dim o As Long = SelPdfNuovoOggetto()
    selPdfOggetti(o) = "<< /Type /XObject /Subtype /Image /Width " & pw & " /Height " & ph & _
                    " /ColorSpace /DeviceRGB /BitsPerComponent 8 /Length " & Len(px) & " >>" & Chr(10) & "stream" & Chr(10) & px & Chr(10) & "endstream"
    Dim nome As String = "Im" & o
    selPdfImmagini &= "/" & nome & " " & o & " 0 R "
    Dim x As Double = 40 + (515 - dw) / 2
    selPdfY -= dh
    selPdfFlusso &= "q " & SelPdfNum(dw) & " 0 0 " & SelPdfNum(dh) & " " & SelPdfNum(x) & " " & SelPdfNum(selPdfY) & " cm /" & nome & " Do Q" & Chr(10)
    selPdfY -= 12
End Sub

Function SelPdfFile() As String
    Dim r As String = "%PDF-1.4" & Chr(10) & "%" & Chr(226, 227, 207, 211) & Chr(10)
    Dim kids As String
    For i As Long = 0 To selPdfPagineN - 1
        kids &= selPdfPagine(i) & " 0 R "
    Next
    selPdfOggetti(1) = "<< /Type /Catalog /Pages 2 0 R >>"
    selPdfOggetti(2) = "<< /Type /Pages /Kids [" & kids & "] /Count " & selPdfPagineN & " >>"
    selPdfOggetti(3) = "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>"
    selPdfOggetti(4) = "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Bold /Encoding /WinAnsiEncoding >>"
    Dim posizioni(0 To selPdfN) As Long
    For i As Long = 1 To selPdfN
        posizioni(i) = Len(r)
        r &= i & " 0 obj" & Chr(10) & selPdfOggetti(i) & Chr(10) & "endobj" & Chr(10)
    Next
    Dim xref As Long = Len(r)
    r &= "xref" & Chr(10) & "0 " & (selPdfN + 1) & Chr(10) & "0000000000 65535 f " & Chr(10)
    For i As Long = 1 To selPdfN
        r &= Right("0000000000" & posizioni(i), 10) & " 00000 n " & Chr(10)
    Next
    r &= "trailer" & Chr(10) & "<< /Size " & (selPdfN + 1) & " /Root 1 0 R >>" & Chr(10) & "startxref" & Chr(10) & xref & Chr(10) & "%%EOF" & Chr(10)
    Return r
End Function

Sub SelCreaPdf(ByVal proprietario As HWND, ByVal b As Long)
    Dim nomeBase As String = SelNomeScheda(b)
    Dim vietati As String = "\/:*?""<>|"
    For i As Long = 1 To Len(vietati)
        nomeBase = SostituisciTesto(nomeBase, Mid(vietati, i, 1), "-")
    Next
    Dim buffer As ZString * 1100
    buffer = nomeBase & ".pdf"
    Dim filtro As String = "PDF (*.pdf)" & Chr(0) & "*.pdf" & Chr(0) & Chr(0)
    Dim titolo As String = TX("sel.salva_pdf", "Salva la scheda tecnica")
    Dim cartella As String = CartellaProgettiPredefinita()
    Dim ofn As OPENFILENAME
    ofn.lStructSize = SizeOf(OPENFILENAME)
    ofn.hwndOwner = proprietario
    ofn.lpstrFilter = StrPtr(filtro)
    ofn.lpstrFile = @buffer
    ofn.nMaxFile = 1100
    ofn.lpstrTitle = StrPtr(titolo)
    Dim estensione As ZString * 8 = "pdf"
    ofn.lpstrDefExt = @estensione
    If CartellaEsiste(cartella) Then
        ofn.lpstrInitialDir = StrPtr(cartella)
    End If
    ofn.Flags = OFN_OVERWRITEPROMPT Or OFN_PATHMUSTEXIST Or OFN_HIDEREADONLY
    If GetSaveFileName(@ofn) = 0 Then
        Exit Sub
    End If
    Dim percorso As String = buffer
    Dim cursore As HCURSOR = SetCursor(LoadCursor(NULL, IDC_WAIT))

    selPdfN = 4
    ReDim selPdfOggetti(0 To selPdfN)
    selPdfPagineN = 0
    Erase selPdfPagine
    selPdfFlusso = ""
    selPdfImmagini = ""
    SelPdfNuovaPagina()
    SelPdfScrivi(40, selPdfY, nomeBase, 18, True)
    selPdfY -= 18
    Dim sotto As String = SelNomeMicro(b)
    If SJTestoDi(selSNodo(b), "produttore") <> "" Then
        sotto = SJTestoDi(selSNodo(b), "produttore") & "  -  " & sotto
    End If
    SelPdfScrivi(40, selPdfY, sotto, 11, False)
    selPdfY -= 16
    Dim foto As String = SelFileScheda(b, "foto")
    If foto <> "" Then
        SelPdfImmagine(foto, 515, 250)
    End If
    SelPreparaTabella(b)
    For i As Long = 0 To selTabN - 1
        If selTabEt(i) = "" Then
            If selPdfY < 90 Then
                SelPdfNuovaPagina()
            End If
            selPdfY -= 6
            selPdfFlusso &= "0.92 0.94 0.97 rg 40 " & SelPdfNum(selPdfY - 4) & " 515 16 re f 0 g" & Chr(10)
            selPdfFlusso &= "0 0.27 0.55 rg" & Chr(10)
            SelPdfScrivi(44, selPdfY, selTabVal(i), 10, True)
            selPdfFlusso &= "0 g" & Chr(10)
            selPdfY -= 16
        Else
            Dim righe() As String
            Dim xv As Double = IIf(selTabEt(i) = " ", 44, 200)
            Dim n As Long = SelPdfRighe(selTabVal(i), 9, False, 551 - xv, righe())
            If selPdfY - n * 11.5 < 40 Then
                SelPdfNuovaPagina()
            End If
            If selTabEt(i) <> " " Then
                selPdfFlusso &= "0.35 g" & Chr(10)
                Dim et() As String
                Dim ne As Long = SelPdfRighe(selTabEt(i), 9, False, 150, et())
                For k As Long = 0 To ne - 1
                    SelPdfScrivi(44, selPdfY - k * 11.5, et(k), 9, False)
                Next
                selPdfFlusso &= "0 g" & Chr(10)
                If ne > n Then
                    n = ne
                End If
            End If
            For k As Long = 0 To UBound(righe)
                SelPdfScrivi(xv, selPdfY - k * 11.5, righe(k), 9, False)
            Next
            selPdfY -= n * 11.5 + 2
        End If
    Next
    Dim pin As String = SelFileScheda(b, "pratico")
    If pin <> "" Then
        SelPdfNuovaPagina()
        SelPdfScrivi(40, selPdfY, TX("sel.piedinatura", "Piedinatura") & " - " & nomeBase, 14, True)
        selPdfY -= 20
        SelPdfImmagine(pin, 515, 730)
    End If
    SelPdfChiudiPagina()
    Dim ok As Boolean = ScriviFileBinario(percorso, SelPdfFile())
    selPdfOggetti(0) = ""
    Erase selPdfOggetti
    SetCursor(cursore)
    If ok Then
        ShellExecute(proprietario, "open", StrPtr(percorso), NULL, NULL, SW_SHOWNORMAL)
    Else
        Dim t As String = TX("sel.pdf_errore", "Non sono riuscito a scrivere il file:") & NL() & percorso
        MessaggioVoce(proprietario, StrPtr(t), NOME_APP, MB_ICONERROR)
    End If
End Sub

Const ED_W = 1180
Const ED_H = 760
Const ED_X1 = 250
Const ED_X2 = 720
Const ED_COLW = 450
Const ED_YTOP = 84
Const ED_YMAX = 700

Const E_CHECK = 1
Const E_NUM = 2
Const E_COMBO = 3
Const E_CASELLA = 4
Const E_TESTO = 5
Const E_CONV_TIPO = 6
Const E_CONV_BIT = 7
Const E_CONV_CANALI = 8
Const E_CONV_KSPS = 9
Const E_FILE = 10
Const E_FILE_SCEGLI = 11
Const E_FILE_TOGLI = 12
Const E_ET = 13
Const E_MICRO = 14

Type SelEdCtl
    campo As Long
    fisso As String
    forma As Long
    pagina As Long
    ruolo As Long
    h As HWND
    valore As String
    slot As Long
    nuovoFile As String
    tolto As Boolean
    cambiato As Boolean
End Type

Dim Shared edC() As SelEdCtl
Dim Shared edN As Long
Dim Shared hEd As HWND
Dim Shared edScheda As Long
Dim Shared edNuova As Boolean
Dim Shared edForma As Long
Dim Shared edPagina As Long
Dim Shared edPagine(0 To 1, 0 To 31) As String
Dim Shared edPagineN(0 To 1) As Long
Dim Shared edEsito As Boolean
Dim Shared edRiapri As Boolean
Dim Shared edMicroCambiato As Boolean
Dim Shared edCaricando As Boolean
Dim Shared edId As Long

Declare Function SelEdCampoCambiato(ByVal i As Long) As Boolean

Function SelClona(ByVal n As Long) As Long
    Dim c As Long = SJNuovo(sjN(n).tipo)
    sjN(c).num = sjN(n).num
    sjN(c).s = sjN(n).s
    sjN(c).chiave = sjN(n).chiave
    Dim f As Long = sjN(n).figlio
    Do While f >= 0
        SJAggiungiFiglio(c, SelClona(f))
        f = sjN(f).fratello
    Loop
    Return c
End Function

Function SelPaginaEditor(ByVal forma As Long, ByRef idGruppo As String) As Long
    For k As Long = 0 To edPagineN(forma) - 1
        If edPagine(forma, k) = idGruppo Then
            Return k
        End If
    Next
    Dim k As Long = edPagineN(forma)
    edPagine(forma, k) = idGruppo
    edPagineN(forma) = k + 1
    Return k
End Function

Function SelEdNuovo(ByVal campo As Long, ByRef fisso As String, ByVal forma As Long, ByVal pagina As Long, ByVal ruolo As Long, _
                    ByRef classe As String, ByRef testo As String, ByVal stile As DWORD, ByVal x As Long, ByVal y As Long, _
                    ByVal w As Long, ByVal h As Long, ByVal stileEx As DWORD = 0) As Long
    ReDim Preserve edC(0 To edN)
    Dim i As Long = edN
    edC(i).campo = campo
    edC(i).fisso = fisso
    edC(i).forma = forma
    edC(i).pagina = pagina
    edC(i).ruolo = ruolo
    edC(i).h = CreaControllo(classe, testo, stile, x, y, w, h, IDC_ED_CAMPO0 + edId, stileEx)
    edId += 1
    ShowWindow(edC(i).h, SW_HIDE)
    edN += 1
    Return i
End Function

Sub SelEdRiga(ByRef col As Long, ByRef y As Long, ByVal alto As Long)
    If y + alto > ED_YMAX AndAlso col = 0 Then
        col = 1
        y = ED_YTOP
    End If
End Sub

Sub SelEdCreaCampo(ByVal c As Long, ByVal forma As Long, ByVal pagina As Long, ByRef col As Long, ByRef y As Long)
    Dim x As Long
    Dim t As String = selCEt(c) & IIf(selCUnita(c) <> "", " (" & selCUnita(c) & ")", "")
    Select Case selCTipo(c)
        Case "checkbox"
            SelEdRiga(col, y, 26)
            x = IIf(col = 0, ED_X1, ED_X2) + IIf(selCPadre(c) >= 0, 20, 0)
            SelEdNuovo(c, "", forma, pagina, E_CHECK, "BUTTON", selCEt(c), BS_AUTO3STATE Or WS_TABSTOP, x, y, ED_COLW - 20, 22)
            y += 26
        Case "numero"
            SelEdRiga(col, y, 28)
            x = IIf(col = 0, ED_X1, ED_X2) + IIf(selCPadre(c) >= 0, 20, 0)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", t & ":", SS_LEFT Or SS_NOPREFIX, x, y + 3, 230, 20)
            SelEdNuovo(c, "", forma, pagina, E_NUM, "EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, x + 235, y, 110, 24, WS_EX_CLIENTEDGE)
            y += 28
        Case "elenco"
            SelEdRiga(col, y, 28)
            x = IIf(col = 0, ED_X1, ED_X2) + IIf(selCPadre(c) >= 0, 20, 0)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", t & ":", SS_LEFT Or SS_NOPREFIX, x, y + 3, 230, 20)
            Dim k As Long = SelEdNuovo(c, "", forma, pagina, E_COMBO, "COMBOBOX", "", CBS_DROPDOWN Or CBS_AUTOHSCROLL Or WS_TABSTOP, x + 235, y, ED_COLW - 245, 600)
            Dim v() As String
            Dim nv As Long = SelValoriCampo(c, v())
            For q As Long = 0 To nv - 1
                SendMessage(edC(k).h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(v(q))))
            Next
            y += 28
        Case "testo"
            Dim righe As Long = IIf(selCRighe(c) > 1, selCRighe(c), 1)
            SelEdRiga(col, y, 8 + righe * 20)
            x = IIf(col = 0, ED_X1, ED_X2)
            If righe > 1 Then
                SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", t & ":", SS_LEFT Or SS_NOPREFIX, x, y, ED_COLW - 10, 20)
                y += 22
                SelEdNuovo(c, "", forma, pagina, E_TESTO, "EDIT", "", ES_MULTILINE Or ES_WANTRETURN Or ES_AUTOVSCROLL Or WS_TABSTOP, x, y, ED_COLW - 10, righe * 18 + 6, WS_EX_CLIENTEDGE)
                y += righe * 18 + 12
            Else
                SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", t & ":", SS_LEFT Or SS_NOPREFIX, x, y + 3, 230, 20)
                SelEdNuovo(c, "", forma, pagina, E_TESTO, "EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, x + 235, y, ED_COLW - 245, 24, WS_EX_CLIENTEDGE)
                y += 28
            End If
        Case "multi"
            Dim v() As String
            Dim nv As Long = SelValoriCampo(c, v())
            SelEdRiga(col, y, 24 + ((nv + 1) \ 2) * 24)
            x = IIf(col = 0, ED_X1, ED_X2) + IIf(selCPadre(c) >= 0, 20, 0)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", t & ":", SS_LEFT Or SS_NOPREFIX, x, y, ED_COLW - 10, 20)
            y += 22
            For q As Long = 0 To nv - 1
                Dim xq As Long = x + 16 + IIf(q Mod 2 = 0, 0, (ED_COLW - 30) \ 2)
                Dim k As Long = SelEdNuovo(c, "", forma, pagina, E_CASELLA, "BUTTON", v(q), BS_AUTOCHECKBOX Or WS_TABSTOP, xq, y, (ED_COLW - 40) \ 2, 22)
                edC(k).valore = v(q)
                If q Mod 2 = 1 OrElse q = nv - 1 Then
                    y += 24
                End If
            Next
        Case "convertitori"
            SelEdRiga(col, y, 22 + 22 + 3 * 28)
            x = IIf(col = 0, ED_X1, ED_X2)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", t & ":", SS_LEFT Or SS_NOPREFIX, x, y, ED_COLW - 10, 20)
            y += 22
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", TX("sel.ed_tipo", "Tipo"), SS_LEFT, x + 16, y, 180, 18)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", "Bit", SS_LEFT, x + 216, y, 60, 18)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", TX("sel.canali", "Canali"), SS_LEFT, x + 286, y, 70, 18)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", "kSPS", SS_LEFT, x + 366, y, 70, 18)
            y += 20
            Dim v() As String
            Dim nv As Long = SelValoriCampo(c, v())
            For s As Long = 0 To 2
                Dim k As Long = SelEdNuovo(c, "", forma, pagina, E_CONV_TIPO, "COMBOBOX", "", CBS_DROPDOWN Or CBS_AUTOHSCROLL Or WS_TABSTOP, x + 16, y, 190, 300)
                edC(k).slot = s
                For q As Long = 0 To nv - 1
                    SendMessage(edC(k).h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(v(q))))
                Next
                SendMessage(edC(k).h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(selNonSpec)))
                k = SelEdNuovo(c, "", forma, pagina, E_CONV_BIT, "EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, x + 216, y, 60, 24, WS_EX_CLIENTEDGE)
                edC(k).slot = s
                k = SelEdNuovo(c, "", forma, pagina, E_CONV_CANALI, "EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, x + 286, y, 70, 24, WS_EX_CLIENTEDGE)
                edC(k).slot = s
                k = SelEdNuovo(c, "", forma, pagina, E_CONV_KSPS, "EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, x + 366, y, 70, 24, WS_EX_CLIENTEDGE)
                edC(k).slot = s
                y += 28
            Next
            y += 4
        Case "file"
            SelEdRiga(col, y, 28)
            x = IIf(col = 0, ED_X1, ED_X2)
            SelEdNuovo(c, "", forma, pagina, E_ET, "STATIC", t & ":", SS_LEFT Or SS_NOPREFIX, x, y + 3, 180, 20)
            SelEdNuovo(c, "", forma, pagina, E_FILE, "STATIC", "", SS_LEFT Or SS_NOPREFIX Or SS_PATHELLIPSIS, x + 185, y + 3, 120, 20)
            SelEdNuovo(c, "", forma, pagina, E_FILE_SCEGLI, "BUTTON", TX("sel.scegli", "Scegli..."), BS_PUSHBUTTON Or WS_TABSTOP, x + 310, y, 80, 24)
            SelEdNuovo(c, "", forma, pagina, E_FILE_TOGLI, "BUTTON", TX("sel.togli", "Togli"), BS_PUSHBUTTON Or WS_TABSTOP, x + 394, y, 50, 24)
            y += 28
    End Select
    For d As Long = 0 To selCN - 1
        If selCPadre(d) = c Then
            SelEdCreaCampo(d, forma, pagina, col, y)
        End If
    Next
End Sub

Sub SelEdCreaFisso(ByRef chiave As String, ByRef etichetta As String, ByVal forma As Long, ByVal ruolo As Long, ByRef y As Long)
    SelEdNuovo(-1, chiave, forma, 0, E_ET, "STATIC", etichetta & ":", SS_LEFT Or SS_NOPREFIX, ED_X1, y + 3, 230, 20)
    If ruolo = E_MICRO Then
        Dim k As Long = SelEdNuovo(-1, chiave, forma, 0, E_MICRO, "COMBOBOX", "", CBS_DROPDOWN Or CBS_AUTOHSCROLL Or CBS_SORT Or WS_TABSTOP, ED_X1 + 235, y, 450, 600)
        For m As Long = 0 To selMN - 1
            SendMessage(edC(k).h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(selMId(m))))
        Next
    Else
        SelEdNuovo(-1, chiave, forma, 0, E_TESTO, "EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, ED_X1 + 235, y, 450, 24, WS_EX_CLIENTEDGE)
    End If
    y += 30
End Sub

Sub SelEdCreaControlli()
    edN = 0
    edId = 0
    Erase edC
    For f As Long = 0 To 1
        edPagineN(f) = 0
        SelPaginaEditor(f, "_id")
        Dim y As Long = ED_YTOP
        If f = 0 Then
            SelEdCreaFisso("id", TX("sel.ed_cartella", "Cartella (identificativo)"), 0, E_TESTO, y)
            SelEdCreaFisso("nome", TX("sel.nome", "Nome"), 0, E_TESTO, y)
            SelEdCreaFisso("codice", TX("sel.codice", "Codice"), 0, E_TESTO, y)
            SelEdCreaFisso("micro", TX("sel.sez_micro", "Microcontrollore"), 0, E_MICRO, y)
            SelEdCreaFisso("licenza", TX("sel.licenza", "Licenza dei file"), 0, E_TESTO, y)
            SelEdCreaFisso("note", TX("sel.note", "Note"), 0, E_TESTO, y)
        Else
            SelEdCreaFisso("nome", TX("sel.nome", "Nome"), 1, E_TESTO, y)
            SelEdCreaFisso("produttore", TX("sel.produttore", "Produttore"), 1, E_TESTO, y)
            SelEdCreaFisso("famiglia", TX("sel.famiglia", "Famiglia"), 1, E_TESTO, y)
            SelEdCreaFisso("note", TX("sel.note", "Note"), 1, E_TESTO, y)
        End If
        For g As Long = 0 To selGrN - 1
            Dim col As Long = 0
            y = ED_YTOP
            Dim pagina As Long = -1
            For c As Long = 0 To selCN - 1
                If selCPadre(c) >= 0 OrElse selCGruppo(c) <> selGrId(g) Then
                    Continue For
                End If
                Dim mia As Boolean
                If f = 0 Then
                    mia = CBool(selCDove(c) = "scheda" OrElse selCDove(c) = "entrambi")
                Else
                    mia = CBool(selCDove(c) = "micro" OrElse selCDove(c) = "entrambi")
                End If
                If mia = False Then
                    Continue For
                End If
                If pagina < 0 Then
                    pagina = SelPaginaEditor(f, selGrId(g))
                End If
                SelEdCreaCampo(c, f, pagina, col, y)
            Next
        Next
    Next
End Sub

Function SelEdTesto(ByVal h As HWND) As String
    Dim n As Long = GetWindowTextLength(h)
    Dim t As String = Space(n + 1)
    GetWindowText(h, StrPtr(t), n + 1)
    Return Trim(Left(t, n))
End Function

Sub SelEdMostra()
    For i As Long = 0 To edN - 1
        ShowWindow(edC(i).h, IIf(edC(i).forma = edForma AndAlso edC(i).pagina = edPagina, SW_SHOW, SW_HIDE))
    Next
    Dim h As HWND = GetDlgItem(hEd, IDC_ED_GRUPPI)
    SendMessage(h, LB_RESETCONTENT, 0, 0)
    For k As Long = 0 To edPagineN(edForma) - 1
        Dim t As String
        If edPagine(edForma, k) = "_id" Then
            t = IIf(edForma = 0, TX("sel.ed_identita_s", "Nome e codice"), TX("sel.ed_identita_m", "Nome e famiglia"))
        Else
            For g As Long = 0 To selGrN - 1
                If selGrId(g) = edPagine(edForma, k) Then
                    t = selGrEt(g)
                End If
            Next
        End If
        SendMessage(h, LB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
    Next
    SendMessage(h, LB_SETCURSEL, edPagina, 0)
    CheckDlgButton(hEd, IDC_ED_SCHEDA, IIf(edForma = 0, BST_CHECKED, BST_UNCHECKED))
    CheckDlgButton(hEd, IDC_ED_MICRO, IIf(edForma = 1, BST_CHECKED, BST_UNCHECKED))
End Sub

Sub SelEdCarica(ByVal forma As Long, ByVal o As Long)
    edCaricando = True
    For i As Long = 0 To edN - 1
        If edC(i).forma <> forma Then
            Continue For
        End If
        edC(i).nuovoFile = ""
        edC(i).tolto = False
        edC(i).cambiato = False
        Dim chiave As String = IIf(edC(i).campo >= 0, selCChiave(SelMax(edC(i).campo, 0)), edC(i).fisso)
        Select Case edC(i).ruolo
            Case E_TESTO, E_NUM
                Dim t As String
                If o >= 0 Then
                    t = SJTestoDi(o, chiave)
                End If
                SetWindowText(edC(i).h, StrPtr(t))
            Case E_COMBO, E_MICRO
                Dim t As String
                If o >= 0 Then
                    t = SJTestoDi(o, chiave)
                End If
                SetWindowText(edC(i).h, StrPtr(t))
            Case E_CHECK
                Dim stato As Long = BST_INDETERMINATE
                If o >= 0 AndAlso SJTrova(o, chiave) >= 0 Then
                    stato = IIf(SJBoolDi(o, chiave), BST_CHECKED, BST_UNCHECKED)
                End If
                SendMessage(edC(i).h, BM_SETCHECK, stato, 0)
            Case E_CASELLA
                Dim v() As String
                Dim n As Long
                If o >= 0 Then
                    n = SJListaTesti(SJTrova(o, chiave), v())
                End If
                SendMessage(edC(i).h, BM_SETCHECK, IIf(SelContiene(v(), n, edC(i).valore), BST_CHECKED, BST_UNCHECKED), 0)
            Case E_CONV_TIPO, E_CONV_BIT, E_CONV_CANALI, E_CONV_KSPS
                Dim t As String
                Dim l As Long = IIf(o >= 0, SJTrova(o, chiave), -1)
                If l >= 0 AndAlso sjN(l).tipo = SJ_LISTA Then
                    Dim f As Long = sjN(l).figlio
                    Dim s As Long = 0
                    Do While f >= 0 AndAlso s < edC(i).slot
                        f = sjN(f).fratello
                        s += 1
                    Loop
                    If f >= 0 Then
                        Select Case edC(i).ruolo
                            Case E_CONV_TIPO
                                t = SJTestoDi(f, "tipo")
                            Case E_CONV_BIT
                                t = SJTestoDi(f, "bit")
                            Case E_CONV_CANALI
                                t = SJTestoDi(f, "canali")
                            Case E_CONV_KSPS
                                t = SJTestoDi(f, "ksps")
                        End Select
                    End If
                End If
                SetWindowText(edC(i).h, StrPtr(t))
            Case E_FILE
                Dim t As String
                If o >= 0 Then
                    t = SJTestoDi(o, chiave)
                End If
                If t = "" Then
                    t = TX("sel.nessun_file", "(nessun file)")
                End If
                SetWindowText(edC(i).h, StrPtr(t))
        End Select
    Next
    edCaricando = False
End Sub

Sub SelEdCaricaMicro(ByRef idMicro As String)
    Dim m As Long = SelTrovaMicro(idMicro)
    SelEdCarica(1, IIf(m >= 0, selMNodo(m), -1))
    edMicroCambiato = False
    Dim t As String = TX("sel.ed_dati_micro", "Dati del microcontrollore") & ": " & IIf(idMicro <> "", idMicro, "-")
    SetWindowText(GetDlgItem(hEd, IDC_ED_MICRO), StrPtr(t))
End Sub

Sub SelEdApplica(ByVal forma As Long, ByVal o As Long, ByRef cartella As String)
    For i As Long = 0 To edN - 1
        If edC(i).forma <> forma Then
            Continue For
        End If
        Dim c As Long = edC(i).campo
        Dim chiave As String = IIf(c >= 0, selCChiave(SelMax(c, 0)), edC(i).fisso)
        If chiave = "id" Then
            Continue For
        End If
        If SelEdCampoCambiato(i) = False Then
            Continue For
        End If
        Select Case edC(i).ruolo
            Case E_TESTO, E_COMBO, E_MICRO
                SJImpostaTesto(o, chiave, SelEdTesto(edC(i).h))
            Case E_NUM
                SJImpostaNumero(o, chiave, SelEdTesto(edC(i).h))
            Case E_CHECK
                Dim stato As Long = SendMessage(edC(i).h, BM_GETCHECK, 0, 0)
                If stato = BST_INDETERMINATE Then
                    SJTogli(o, chiave)
                Else
                    SJImpostaBool(o, chiave, CBool(stato = BST_CHECKED))
                End If
            Case E_CASELLA
                Dim prima As Boolean = True
                For j As Long = 0 To i - 1
                    If edC(j).forma = forma AndAlso edC(j).campo = c AndAlso edC(j).ruolo = E_CASELLA Then
                        prima = False
                    End If
                Next
                If prima Then
                    Dim l As Long = SJImposta(o, chiave, SJ_LISTA)
                    For j As Long = i To edN - 1
                        If edC(j).forma = forma AndAlso edC(j).campo = c AndAlso edC(j).ruolo = E_CASELLA Then
                            If SendMessage(edC(j).h, BM_GETCHECK, 0, 0) = BST_CHECKED Then
                                Dim v As Long = SJNuovo(SJ_TESTO)
                                sjN(v).s = edC(j).valore
                                SJAggiungiFiglio(l, v)
                            End If
                        End If
                    Next
                End If
            Case E_CONV_TIPO
                If edC(i).slot = 0 Then
                    Dim l As Long = SJImposta(o, chiave, SJ_LISTA)
                    For s As Long = 0 To 2
                        Dim tipoC As String
                        Dim bitC As String
                        Dim canC As String
                        Dim kspsC As String
                        For j As Long = 0 To edN - 1
                            If edC(j).forma = forma AndAlso edC(j).campo = c AndAlso edC(j).slot = s Then
                                Select Case edC(j).ruolo
                                    Case E_CONV_TIPO
                                        tipoC = SelEdTesto(edC(j).h)
                                    Case E_CONV_BIT
                                        bitC = SelEdTesto(edC(j).h)
                                    Case E_CONV_CANALI
                                        canC = SelEdTesto(edC(j).h)
                                    Case E_CONV_KSPS
                                        kspsC = SelEdTesto(edC(j).h)
                                End Select
                            End If
                        Next
                        If tipoC <> "" OrElse bitC <> "" OrElse canC <> "" OrElse kspsC <> "" Then
                            Dim e As Long = SJNuovo(SJ_OGGETTO)
                            SJImpostaTesto(e, "tipo", IIf(tipoC <> "", tipoC, selNonSpec))
                            SJImpostaNumero(e, "bit", bitC)
                            SJImpostaNumero(e, "canali", canC)
                            SJImpostaNumero(e, "ksps", kspsC)
                            SJAggiungiFiglio(l, e)
                        End If
                    Next
                End If
            Case E_FILE
                If edC(i).tolto Then
                    SJTogli(o, chiave)
                ElseIf edC(i).nuovoFile <> "" Then
                    Dim nome As String = selCNomeFile(SelMax(c, 0))
                    Dim est As String = LCase(Mid(edC(i).nuovoFile, InStrRev(edC(i).nuovoFile, ".")))
                    If nome = "" Then
                        nome = chiave & est
                    ElseIf LCase(Mid(nome, InStrRev(nome, "."))) <> est Then
                        nome = Left(nome, InStrRev(nome, ".") - 1) & est
                    End If
                    FileCopy(edC(i).nuovoFile, cartella & "\" & nome)
                    SJImpostaTesto(o, chiave, nome)
                End If
        End Select
    Next
End Sub

Function SelEdCampoCambiato(ByVal i As Long) As Boolean
    If edC(i).ruolo = E_FILE Then
        Return CBool(edC(i).tolto OrElse edC(i).nuovoFile <> "")
    End If
    If edC(i).campo < 0 Then
        Return edC(i).cambiato
    End If
    For j As Long = 0 To edN - 1
        If CBool(edC(j).forma = edC(i).forma) AndAlso CBool(edC(j).campo = edC(i).campo) AndAlso edC(j).cambiato Then
            Return True
        End If
    Next
    Return False
End Function

Function SelIdValido(ByRef id As String) As Boolean
    If id = "" Then
        Return False
    End If
    For i As Long = 1 To Len(id)
        If InStr("abcdefghijklmnopqrstuvwxyz0123456789-_.", Mid(id, i, 1)) = 0 Then
            Return False
        End If
    Next
    Return True
End Function

Function SelEdSalva() As Boolean
    Dim idS As String
    Dim idM As String
    For i As Long = 0 To edN - 1
        If edC(i).forma = 0 AndAlso edC(i).ruolo <> E_ET AndAlso edC(i).fisso = "id" Then
            idS = LCase(SelEdTesto(edC(i).h))
        ElseIf edC(i).forma = 0 AndAlso edC(i).ruolo <> E_ET AndAlso edC(i).fisso = "micro" Then
            idM = LCase(SelEdTesto(edC(i).h))
        End If
    Next
    If SelIdValido(idS) = False Then
        Dim t As String = TX("sel.id_non_valido", "La cartella (identificativo) della scheda può contenere solo lettere minuscole, cifre, - e _ .")
        MessaggioVoce(hEd, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    If edNuova AndAlso SelTrovaScheda(idS) >= 0 Then
        Dim t As String = TX("sel.id_esiste", "Esiste già una scheda con questa cartella:") & " " & idS
        MessaggioVoce(hEd, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    If idM <> "" AndAlso SelIdValido(idM) = False Then
        Dim t As String = TX("sel.idm_non_valido", "Il nome della cartella del microcontrollore può contenere solo lettere minuscole, cifre, - e _ .")
        MessaggioVoce(hEd, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    Dim cartS As String = SelCartellaUtente() & "\schede\" & idS
    SelCreaCartella(cartS)
    Dim oS As Long
    If edNuova = False AndAlso edScheda >= 0 Then
        oS = SelClona(selSNodo(edScheda))
    Else
        oS = SJNuovo(SJ_OGGETTO)
    End If
    SJImpostaTesto(oS, "id", idS)
    SelEdApplica(0, oS, cartS)
    SJImpostaTesto(oS, "micro", idM)
    If ScriviFileBinario(cartS & "\dati.json", SJScrivi(oS, 0) & Chr(13, 10)) = False Then
        Dim t As String = TX("sel.pdf_errore", "Non sono riuscito a scrivere il file:") & NL() & cartS & "\dati.json"
        MessaggioVoce(hEd, StrPtr(t), NOME_APP, MB_ICONERROR)
        Return False
    End If
    If idM <> "" AndAlso (edMicroCambiato OrElse SelTrovaMicro(idM) < 0) Then
        Dim cartM As String = SelCartellaUtente() & "\micro\" & idM
        SelCreaCartella(cartM)
        Dim m As Long = SelTrovaMicro(idM)
        Dim oM As Long = IIf(m >= 0, SelClona(selMNodo(m)), SJNuovo(SJ_OGGETTO))
        SJImpostaTesto(oM, "id", idM)
        SelEdApplica(1, oM, cartM)
        If SJTestoDi(oM, "nome") = "" Then
            SJImpostaTesto(oM, "nome", UCase(idM))
        End If
        ScriviFileBinario(cartM & "\dati.json", SJScrivi(oM, 0) & Chr(13, 10))
    End If
    selScelta = -1
    selCaricato = False
    SelCaricaDatabase()
    selScelta = SelTrovaScheda(idS)
    Return True
End Function

Function SelEdIndice(ByVal h As HWND) As Long
    For i As Long = 0 To edN - 1
        If edC(i).h = h Then
            Return i
        End If
    Next
    Return -1
End Function

Declare Function SelApriNuovoCampo(ByVal proprietario As HWND) As Boolean

Function WndProcSelEditor(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_CREATE
            hEd = hWin
            hGenitoreControlli = hWin
            Dim ht As HWND = CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX Or SS_ENDELLIPSIS, 10, 10, ED_W - 20, 28, IDC_ED_TITOLO)
            SendMessage(ht, WM_SETFONT, Cast(WPARAM, selFontTitolo), TRUE)
            CreaControllo("BUTTON", TX("sel.ed_dati_scheda", "Dati della scheda"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE Or WS_TABSTOP Or WS_GROUP, 10, 44, 230, 28, IDC_ED_SCHEDA)
            CreaControllo("BUTTON", TX("sel.ed_dati_micro", "Dati del microcontrollore"), BS_AUTORADIOBUTTON Or BS_PUSHLIKE, ED_X1, 44, 460, 28, IDC_ED_MICRO)
            CreaControllo("LISTBOX", "", LBS_NOTIFY Or LBS_NOINTEGRALHEIGHT Or WS_TABSTOP, 10, ED_YTOP, 225, 20 * 10 + 6, IDC_ED_GRUPPI, WS_EX_CLIENTEDGE)
            SelEdCreaControlli()
            CreaControllo("BUTTON", TX("sel.ed_nuovo_campo", "Aggiungi un campo..."), BS_PUSHBUTTON Or WS_TABSTOP, 10, ED_H - 40, 190, 30, IDC_ED_CAMPO)
            CreaControllo("BUTTON", TX("sel.ed_salva", "Salva"), BS_DEFPUSHBUTTON Or WS_TABSTOP, ED_W - 10 - 100 - 8 - 120, ED_H - 40, 120, 30, IDC_ED_SALVA)
            CreaControllo("BUTTON", TX("ui.annulla", "Annulla"), BS_PUSHBUTTON Or WS_TABSTOP, ED_W - 10 - 100, ED_H - 40, 100, 30, IDC_ED_ANNULLA)
            Dim titolo As String
            If edNuova Then
                titolo = TX("sel.ed_titolo_nuova", "Nuova scheda")
                SelEdCarica(0, -1)
                If edScheda >= 0 Then
                    For i As Long = 0 To edN - 1
                        If edC(i).forma = 0 AndAlso edC(i).ruolo <> E_ET AndAlso edC(i).fisso = "micro" Then
                            Dim t As String = SJTestoDi(selSNodo(edScheda), "micro")
                            SetWindowText(edC(i).h, StrPtr(t))
                        End If
                    Next
                End If
            Else
                titolo = TX("sel.ed_titolo", "Modifica:") & " " & SelNomeScheda(edScheda)
                SelEdCarica(0, selSNodo(edScheda))
                For i As Long = 0 To edN - 1
                    If edC(i).forma = 0 AndAlso edC(i).ruolo <> E_ET AndAlso edC(i).fisso = "id" Then
                        SetWindowText(edC(i).h, StrPtr(selSId(edScheda)))
                        SendMessage(edC(i).h, EM_SETREADONLY, TRUE, 0)
                    End If
                Next
            End If
            SetWindowText(ht, StrPtr(titolo))
            Dim idM As String
            For i As Long = 0 To edN - 1
                If edC(i).forma = 0 AndAlso edC(i).ruolo <> E_ET AndAlso edC(i).fisso = "micro" Then
                    idM = SelEdTesto(edC(i).h)
                End If
            Next
            SelEdCaricaMicro(idM)
            edForma = 0
            edPagina = 0
            SelEdMostra()
            Return 0

        Case WM_COMMAND
            Dim id As Long = LOWORD(wParam)
            Dim notifica As Long = HIWORD(wParam)
            If id >= IDC_ED_CAMPO0 AndAlso id < IDC_ED_CAMPO0 + edId Then
                Dim i As Long = SelEdIndice(Cast(HWND, lParam))
                If i < 0 Then
                    Return 0
                End If
                If edCaricando = False Then
                    If notifica = EN_CHANGE OrElse notifica = BN_CLICKED OrElse notifica = CBN_SELCHANGE OrElse notifica = CBN_EDITCHANGE Then
                        edC(i).cambiato = True
                        If edC(i).forma = 1 Then
                            edMicroCambiato = True
                        End If
                    End If
                End If
                Select Case edC(i).ruolo
                    Case E_MICRO
                        If notifica = CBN_SELCHANGE Then
                            Dim s As Long = SendMessage(edC(i).h, CB_GETCURSEL, 0, 0)
                            If s >= 0 Then
                                Dim lt As Long = SendMessage(edC(i).h, CB_GETLBTEXTLEN, s, 0)
                                Dim t As String = Space(lt + 1)
                                SendMessage(edC(i).h, CB_GETLBTEXT, s, Cast(LPARAM, StrPtr(t)))
                                SelEdCaricaMicro(Left(t, lt))
                            End If
                        ElseIf notifica = CBN_KILLFOCUS Then
                            Dim t As String = SelEdTesto(edC(i).h)
                            If SelTrovaMicro(t) < 0 Then
                                SelEdCaricaMicro(t)
                            End If
                        End If
                    Case E_FILE_SCEGLI
                        Dim buffer As ZString * 1100
                        Dim filtro As String = TX("sel.filtro_file", "Immagini e PDF") & " (*.png;*.jpg;*.jpeg;*.bmp;*.pdf)" & Chr(0) & "*.png;*.jpg;*.jpeg;*.bmp;*.pdf" & Chr(0) & Chr(0)
                        Dim ofn As OPENFILENAME
                        ofn.lStructSize = SizeOf(OPENFILENAME)
                        ofn.hwndOwner = hWin
                        ofn.lpstrFilter = StrPtr(filtro)
                        ofn.lpstrFile = @buffer
                        ofn.nMaxFile = 1100
                        ofn.Flags = OFN_FILEMUSTEXIST Or OFN_HIDEREADONLY
                        If GetOpenFileName(@ofn) <> 0 Then
                            For j As Long = 0 To edN - 1
                                If edC(j).forma = edC(i).forma AndAlso edC(j).campo = edC(i).campo AndAlso edC(j).ruolo = E_FILE Then
                                    edC(j).nuovoFile = buffer
                                    edC(j).tolto = False
                                    Dim nomeF As String = Mid(buffer, InStrRev(buffer, "\") + 1)
                                    SetWindowText(edC(j).h, StrPtr(nomeF))
                                End If
                            Next
                        End If
                    Case E_FILE_TOGLI
                        For j As Long = 0 To edN - 1
                            If edC(j).forma = edC(i).forma AndAlso edC(j).campo = edC(i).campo AndAlso edC(j).ruolo = E_FILE Then
                                edC(j).nuovoFile = ""
                                edC(j).tolto = True
                                Dim t As String = TX("sel.nessun_file", "(nessun file)")
                                SetWindowText(edC(j).h, StrPtr(t))
                            End If
                        Next
                End Select
                Return 0
            End If
            Select Case id
                Case IDC_ED_SCHEDA
                    edForma = 0
                    edPagina = 0
                    SelEdMostra()
                Case IDC_ED_MICRO
                    edForma = 1
                    edPagina = 0
                    SelEdMostra()
                Case IDC_ED_GRUPPI
                    If notifica = LBN_SELCHANGE Then
                        edPagina = SendMessage(GetDlgItem(hWin, IDC_ED_GRUPPI), LB_GETCURSEL, 0, 0)
                        SelEdMostra()
                    End If
                Case IDC_ED_CAMPO
                    If SelApriNuovoCampo(hWin) Then
                        If SelEdSalva() Then
                            edEsito = True
                            edRiapri = True
                            DestroyWindow(hWin)
                        End If
                    End If
                Case IDC_ED_SALVA
                    If SelEdSalva() Then
                        edEsito = True
                        DestroyWindow(hWin)
                    End If
                Case IDC_ED_ANNULLA, IDCANCEL
                    DestroyWindow(hWin)
            End Select
            Return 0

        Case WM_CLOSE
            DestroyWindow(hWin)
            Return 0

        Case WM_DESTROY
            hEd = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function SelApriEditor(ByVal proprietario As HWND, ByVal b As Long, ByVal nuova As Boolean) As Boolean
    SelRegistraClassi()
    Dim esito As Boolean = False
    Do
        edScheda = b
        edNuova = nuova
        edEsito = False
        edRiapri = False
        hEd = SelCreaFinestra(proprietario, selClasseEditor, TX("sel.ed_finestra", "Database schede e microcontrollori"), ED_W, ED_H)
        If hEd = NULL Then
            Exit Do
        End If
        AssicuraVisibile(hEd)
        SelCicloModale(proprietario, hEd)
        If edEsito Then
            esito = True
        End If
        If edRiapri = False Then
            Exit Do
        End If
        b = selScelta
        nuova = False
    Loop
    Return esito
End Function

Dim Shared hCampo As HWND
Dim Shared campoEsito As Boolean

Function SelTestoCombo(ByVal h As HWND) As Long
    Return SendMessage(h, CB_GETCURSEL, 0, 0)
End Function

Function SelSalvaNuovoCampo() As Boolean
    Dim chiave As String = LCase(SelEdTesto(GetDlgItem(hCampo, IDC_AC_CHIAVE)))
    If SelIdValido(chiave) = False OrElse InStr(chiave, "-") > 0 OrElse InStr(chiave, ".") > 0 Then
        Dim t As String = TX("sel.chiave_non_valida", "La chiave del campo può contenere solo lettere minuscole, cifre e _ .")
        MessaggioVoce(hCampo, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    If SelTrovaCampo(chiave) >= 0 OrElse chiave = "nome" OrElse chiave = "codice" OrElse chiave = "micro" OrElse chiave = "id" Then
        Dim t As String = TX("sel.chiave_esiste", "Esiste già un campo con questa chiave:") & " " & chiave
        MessaggioVoce(hCampo, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    Dim it As String = SelEdTesto(GetDlgItem(hCampo, IDC_AC_IT))
    If it = "" Then
        Dim t As String = TX("sel.manca_etichetta", "Scrivi il nome del campo in italiano.")
        MessaggioVoce(hCampo, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    Dim tipi(0 To 5) As String = {"checkbox", "numero", "elenco", "multi", "testo", "file"}
    Dim filtri(0 To 5) As String = {"checkbox", "minimo", "tendina", "caselle", "nessuno", "nessuno"}
    Dim it2 As Long = SelTestoCombo(GetDlgItem(hCampo, IDC_AC_TIPO))
    Dim dv As Long = SelTestoCombo(GetDlgItem(hCampo, IDC_AC_DOVE))
    Dim gr As Long = SelTestoCombo(GetDlgItem(hCampo, IDC_AC_GRUPPO))
    If it2 < 0 Then
        it2 = 0
    End If
    Dim p As String = SelCartellaUtente() & "\campi_utente.json"
    SelCreaCartella(SelCartellaUtente())
    Dim errore As String
    Dim r As Long = SJLeggiFile(p, errore)
    If r < 0 Then
        r = SJNuovo(SJ_OGGETTO)
    End If
    Dim l As Long = SJTrova(r, "campi")
    If l < 0 Then
        l = SJImposta(r, "campi", SJ_LISTA)
    End If
    Dim o As Long = SJNuovo(SJ_OGGETTO)
    SJImpostaTesto(o, "chiave", chiave)
    SJImpostaTesto(o, "dove", IIf(dv = 1, "micro", "scheda"))
    SJImpostaTesto(o, "gruppo", IIf(gr >= 0 AndAlso gr < selGrN, selGrId(SelMax(gr, 0)), "altro"))
    SJImpostaTesto(o, "tipo", tipi(it2))
    SJImpostaTesto(o, "filtro", filtri(it2))
    SJImpostaTesto(o, "it", it)
    SJImpostaTesto(o, "en", SelEdTesto(GetDlgItem(hCampo, IDC_AC_EN)))
    SJImpostaTesto(o, "unita", SelEdTesto(GetDlgItem(hCampo, IDC_AC_UNITA)))
    Dim valori As String = SelEdTesto(GetDlgItem(hCampo, IDC_AC_VALORI))
    If valori <> "" Then
        Dim v() As String
        Dim nv As Long = DividiCampi(valori, ",", v())
        Dim lv As Long = SJImposta(o, "valori", SJ_LISTA)
        For k As Long = 0 To nv - 1
            If Trim(v(k)) <> "" Then
                Dim e As Long = SJNuovo(SJ_TESTO)
                sjN(e).s = Trim(v(k))
                SJAggiungiFiglio(lv, e)
            End If
        Next
    End If
    If tipi(it2) = "file" Then
        SJImpostaTesto(o, "nome_file", chiave & ".png")
    End If
    SJAggiungiFiglio(l, o)
    If ScriviFileBinario(p, SJScrivi(r, 0) & Chr(13, 10)) = False Then
        Dim t As String = TX("sel.pdf_errore", "Non sono riuscito a scrivere il file:") & NL() & p
        MessaggioVoce(hCampo, StrPtr(t), NOME_APP, MB_ICONERROR)
        Return False
    End If
    Return True
End Function

Function WndProcSelCampo(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_CREATE
            hCampo = hWin
            hGenitoreControlli = hWin
            Dim y As Long = 14
            Dim et(0 To 7) As String
            et(0) = TX("sel.ac_chiave", "Chiave (nel file JSON):")
            et(1) = TX("sel.ac_it", "Nome in italiano:")
            et(2) = TX("sel.ac_en", "Nome in inglese:")
            et(3) = TX("sel.ac_tipo", "Tipo:")
            et(4) = TX("sel.ac_dove", "Dato di:")
            et(5) = TX("sel.ac_gruppo", "Gruppo:")
            et(6) = TX("sel.ac_unita", "Unità di misura:")
            et(7) = TX("sel.ac_valori", "Valori (separati da virgole):")
            Dim ids(0 To 7) As Long = {IDC_AC_CHIAVE, IDC_AC_IT, IDC_AC_EN, IDC_AC_TIPO, IDC_AC_DOVE, IDC_AC_GRUPPO, IDC_AC_UNITA, IDC_AC_VALORI}
            For k As Long = 0 To 7
                CreaControllo("STATIC", et(k), SS_LEFT Or SS_NOPREFIX, 14, y + 3, 200, 20, -1)
                If k >= 3 AndAlso k <= 5 Then
                    CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 220, y, 300, 300, ids(k))
                Else
                    CreaControllo("EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, 220, y, 300, 24, ids(k), WS_EX_CLIENTEDGE)
                End If
                y += 32
            Next
            Dim voci(0 To 5) As String
            voci(0) = TX("sel.ac_t_check", "Checkbox (si/no)")
            voci(1) = TX("sel.ac_t_num", "Numero (filtro: almeno)")
            voci(2) = TX("sel.ac_t_elenco", "Un valore da un elenco (menu a tendina)")
            voci(3) = TX("sel.ac_t_multi", "Più valori da un elenco (caselle)")
            voci(4) = TX("sel.ac_t_testo", "Testo libero")
            voci(5) = TX("sel.ac_t_file", "File (immagine o PDF)")
            For k As Long = 0 To 5
                SendMessage(GetDlgItem(hWin, IDC_AC_TIPO), CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(voci(k))))
            Next
            SendMessage(GetDlgItem(hWin, IDC_AC_TIPO), CB_SETCURSEL, 0, 0)
            Dim d1 As String = TX("sel.ed_dati_scheda", "Dati della scheda")
            Dim d2 As String = TX("sel.ed_dati_micro", "Dati del microcontrollore")
            SendMessage(GetDlgItem(hWin, IDC_AC_DOVE), CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(d1)))
            SendMessage(GetDlgItem(hWin, IDC_AC_DOVE), CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(d2)))
            SendMessage(GetDlgItem(hWin, IDC_AC_DOVE), CB_SETCURSEL, IIf(edForma = 1, 1, 0), 0)
            For g As Long = 0 To selGrN - 1
                SendMessage(GetDlgItem(hWin, IDC_AC_GRUPPO), CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(selGrEt(g))))
            Next
            SendMessage(GetDlgItem(hWin, IDC_AC_GRUPPO), CB_SETCURSEL, 0, 0)
            CreaControllo("BUTTON", TX("sel.ac_aggiungi", "Aggiungi"), BS_DEFPUSHBUTTON Or WS_TABSTOP, 300, y + 8, 110, 30, IDOK)
            CreaControllo("BUTTON", TX("ui.annulla", "Annulla"), BS_PUSHBUTTON Or WS_TABSTOP, 418, y + 8, 102, 30, IDCANCEL)
            SetFocus(GetDlgItem(hWin, IDC_AC_CHIAVE))
            Return 0
        Case WM_COMMAND
            Select Case LOWORD(wParam)
                Case IDOK
                    If SelSalvaNuovoCampo() Then
                        campoEsito = True
                        DestroyWindow(hWin)
                    End If
                Case IDCANCEL
                    DestroyWindow(hWin)
            End Select
            Return 0
        Case WM_CLOSE
            DestroyWindow(hWin)
            Return 0
        Case WM_DESTROY
            hCampo = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function SelApriNuovoCampo(ByVal proprietario As HWND) As Boolean
    campoEsito = False
    hCampo = SelCreaFinestra(proprietario, selClasseCampo, TX("sel.ac_titolo", "Aggiungi un campo al database"), 536, 8 * 32 + 70)
    If hCampo = NULL Then
        Return False
    End If
    SelCicloModale(proprietario, hCampo)
    Return campoEsito
End Function

Dim Shared selScaricaUrl As String
Dim Shared selScaricaFile As String
Dim Shared selScaricaErrore As String
Dim Shared selScaricaOk As Boolean
Dim Shared selScaricaFinito As Boolean

Sub SelCancellaCartella(ByRef c As String)
    Dim fd As WIN32_FIND_DATA
    Dim schema As String = c & "\*"
    Dim h As HANDLE = FindFirstFile(StrPtr(schema), @fd)
    If h <> INVALID_HANDLE_VALUE Then
        Do
            Dim nome As String = fd.cFileName
            If nome <> "." AndAlso nome <> ".." Then
                If (fd.dwFileAttributes And FILE_ATTRIBUTE_DIRECTORY) <> 0 Then
                    SelCancellaCartella(c & "\" & nome)
                Else
                    Dim f As String = c & "\" & nome
                    SetFileAttributes(StrPtr(f), FILE_ATTRIBUTE_NORMAL)
                    DeleteFile(StrPtr(f))
                End If
            End If
        Loop While FindNextFile(h, @fd) <> 0
        FindClose(h)
    End If
    RemoveDirectory(StrPtr(c))
End Sub

Function SelInstallaZip(ByVal proprietario As HWND, ByRef zip As String) As Boolean
    Dim nuova As String = CartellaDati() & "\schede_db_nuovo"
    If CartellaEsiste(nuova) Then
        SelCancellaCartella(nuova)
    End If
    Dim errore As String
    Dim cursore As HCURSOR = SetCursor(LoadCursor(NULL, IDC_WAIT))
    Dim ok As Boolean = EstraiZipRatio(zip, nuova, errore)
    SetCursor(cursore)
    If ok = False Then
        Dim t As String = TX("sel.zip_errore", "Non sono riuscito a estrarre il database:") & NL() & errore
        MessaggioVoce(proprietario, StrPtr(t), NOME_APP, MB_ICONERROR)
        Return False
    End If
    Dim radice As String = nuova
    If FileExists(radice & "\campi.json") = 0 Then
        Dim nomi() As String
        Dim n As Long = SelSottocartelle(nuova, nomi())
        radice = ""
        For k As Long = 0 To n - 1
            If FileExists(nuova & "\" & nomi(k) & "\campi.json") <> 0 Then
                radice = nuova & "\" & nomi(k)
            End If
        Next
    End If
    If radice = "" OrElse CartellaEsiste(radice & "\schede") = False Then
        SelCancellaCartella(nuova)
        Dim t As String = TX("sel.zip_non_db", "Il file non contiene un database di schede (manca campi.json).")
        MessaggioVoce(proprietario, StrPtr(t), NOME_APP, MB_ICONERROR)
        Return False
    End If
    Dim cartBase As String = CartellaDati() & "\schede_db_base"
    If CartellaEsiste(cartBase) Then
        SelCancellaCartella(cartBase)
    End If
    If MoveFile(StrPtr(radice), StrPtr(cartBase)) = 0 Then
        Dim t As String = TX("sel.zip_errore", "Non sono riuscito a estrarre il database:") & NL() & cartBase
        MessaggioVoce(proprietario, StrPtr(t), NOME_APP, MB_ICONERROR)
        Return False
    End If
    If CartellaEsiste(nuova) Then
        SelCancellaCartella(nuova)
    End If
    selCaricato = False
    SelRicarica()
    Dim t As String = TX("sel.db_aggiornato", "Database aggiornato:") & " " & selSN & " " & TX("sel.schede", "schede") & ", " & selMN & " " & TX("sel.micro", "microcontrollori") & "."
    MessaggioVoce(proprietario, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
    Return True
End Function

Sub SelFiloScarica(ByVal dati As Any Ptr)
    selScaricaOk = ScaricaFilePico(selScaricaUrl, selScaricaFile, "ratio_db.zip", selScaricaErrore)
    selScaricaFinito = True
End Sub

Function SelUrlDatabase() As String
    Dim u As String = LeggiIni("Schede", "url_database")
    If u = "" Then
        u = SEL_URL_DB
    End If
    Return u
End Function

Sub SelAggiornaDaInternet(ByVal proprietario As HWND)
    selScaricaUrl = SelUrlDatabase()
    selScaricaFile = CartellaDati() & "\ratio_db.zip"
    selScaricaErrore = ""
    selScaricaOk = False
    selScaricaFinito = False
    Dim filo As Any Ptr = ThreadCreate(@SelFiloScarica)
    EnableWindow(proprietario, FALSE)
    Dim cursore As HCURSOR = LoadCursor(NULL, IDC_WAIT)
    Dim m As MSG
    Do While selScaricaFinito = False
        SetCursor(cursore)
        Do While PeekMessage(@m, NULL, 0, 0, PM_REMOVE)
            TranslateMessage(@m)
            DispatchMessage(@m)
        Loop
        Sleep 50, 1
    Loop
    ThreadWait(filo)
    EnableWindow(proprietario, TRUE)
    SetForegroundWindow(proprietario)
    If selScaricaOk = False Then
        Dim t As String = TX("sel.scarica_errore", "Non sono riuscito a scaricare il database da:") & NL() & selScaricaUrl & NL() & NL() & selScaricaErrore
        MessaggioVoce(proprietario, StrPtr(t), NOME_APP, MB_ICONERROR)
        Exit Sub
    End If
    SelInstallaZip(proprietario, selScaricaFile)
    DeleteFile(StrPtr(selScaricaFile))
End Sub

Sub SelCaricaDaFile(ByVal proprietario As HWND)
    Dim buffer As ZString * 1100
    Dim filtro As String = "ZIP (*.zip)" & Chr(0) & "*.zip" & Chr(0) & Chr(0)
    Dim titolo As String = TX("sel.scegli_zip", "Scegli il file del database (ratio_db.zip)")
    Dim ofn As OPENFILENAME
    ofn.lStructSize = SizeOf(OPENFILENAME)
    ofn.hwndOwner = proprietario
    ofn.lpstrFilter = StrPtr(filtro)
    ofn.lpstrFile = @buffer
    ofn.nMaxFile = 1100
    ofn.lpstrTitle = StrPtr(titolo)
    ofn.Flags = OFN_FILEMUSTEXIST Or OFN_HIDEREADONLY
    If GetOpenFileName(@ofn) = 0 Then
        Exit Sub
    End If
    SelInstallaZip(proprietario, buffer)
End Sub

Function SelInfoSetup() As String
    Return TX("sel.setup_cartella", "Database in uso:") & " " & SelCartellaBase() & NL() & _
           TX("sel.setup_utente", "Schede tue:") & " " & SelCartellaUtente()
End Function

Sub SelCreaPaginaSetup(ByVal pagina As Long)
    Dim t As String = TX("sel.setup_testo", "Il database contiene le schede e i microcontrollori che compaiono nella scelta della scheda di un nuovo progetto: foto, piedinatura, schema elettrico e caratteristiche tecniche. Le schede che modifichi o aggiungi restano tue anche quando il database si aggiorna.")
    CreaInPagina(pagina, "STATIC", t, SS_LEFT Or SS_NOPREFIX, X0_SETUP, 64, 580, 66, -1)
    CreaInPagina(pagina, "BUTTON", TX("sel.setup_apri", "Schede e microcontrollori..."), BS_PUSHBUTTON Or WS_TABSTOP, X0_SETUP, 140, 280, 30, IDC_SETUP_DB_EDITOR)
    CreaInPagina(pagina, "STATIC", TX("sel.setup_url", "Indirizzo del database per l'aggiornamento:"), SS_LEFT, X0_SETUP, 196, 580, 20, -1)
    CreaInPagina(pagina, "EDIT", SelUrlDatabase(), ES_AUTOHSCROLL Or WS_TABSTOP, X0_SETUP, 218, 580, 24, IDC_SETUP_DB_URL, WS_EX_CLIENTEDGE)
    CreaInPagina(pagina, "BUTTON", TX("sel.setup_aggiorna", "Aggiorna da internet"), BS_PUSHBUTTON Or WS_TABSTOP, X0_SETUP, 254, 200, 30, IDC_SETUP_DB_AGGIORNA)
    CreaInPagina(pagina, "BUTTON", TX("sel.setup_carica", "Carica da file..."), BS_PUSHBUTTON Or WS_TABSTOP, X0_SETUP + 210, 254, 200, 30, IDC_SETUP_DB_CARICA)
    CreaInPagina(pagina, "STATIC", SelInfoSetup(), SS_LEFT Or SS_NOPREFIX, X0_SETUP, 304, 580, 40, IDC_SETUP_DB_INFO)
End Sub

Sub SelComandoSetup(ByVal id As Long)
    Select Case id
        Case IDC_SETUP_DB_EDITOR
            SelApriBrowser(hSetup, False)
        Case IDC_SETUP_DB_AGGIORNA
            Dim u As String = SelEdTesto(GetDlgItem(hSetup, IDC_SETUP_DB_URL))
            If u <> "" Then
                ScriviIni("Schede", "url_database", IIf(u = SEL_URL_DB, "", u))
            End If
            SelAggiornaDaInternet(hSetup)
        Case IDC_SETUP_DB_CARICA
            SelCaricaDaFile(hSetup)
    End Select
    Dim info As String = SelInfoSetup()
    SetWindowText(GetDlgItem(hSetup, IDC_SETUP_DB_INFO), StrPtr(info))
End Sub
