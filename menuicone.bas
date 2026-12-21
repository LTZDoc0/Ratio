
Const MNI_MAX = 96
Dim Shared mniN As Long
Dim Shared mniChiave(0 To MNI_MAX - 1) As Long
Dim Shared mniColore(0 To MNI_MAX - 1) As Long
Dim Shared mniBitmap(0 To MNI_MAX - 1) As HBITMAP
Dim Shared mniCarattere As String
Dim Shared mniCercato As Boolean
Dim Shared mniRegistro As Integer
Dim Shared mniRegistroFatto As Boolean

Sub MiRegistra(ByRef t As String)
    If mniRegistroFatto Then
        Exit Sub
    End If
    If mniRegistro = 0 Then
        mniRegistro = FreeFile()
        If Open(CartellaDati() & "\menu_icone.log" For Output As #mniRegistro) <> 0 Then
            mniRegistro = 0
            mniRegistroFatto = True
            Exit Sub
        End If
    End If
    Print #mniRegistro, Time() & "  " & t
End Sub

Function MiGlifo(ByVal id As Long, ByRef tinta As Long) As Long
    Dim glifo As Long = 0
    Select Case id
        Case IDM_NUOVO
            glifo = &hE8F4
            tinta = BGR(&hE3, &hA2, &h1A)
        Case IDM_APRI
            glifo = &hE838
            tinta = BGR(&hE3, &hA2, &h1A)
        Case IDM_SCHEDE
            glifo = &hE950
            tinta = BGR(&h2E, &h9E, &h48)
        Case IDM_ESEMPI
            glifo = &hE736
            tinta = BGR(&hB5, &h56, &h2E)
        Case IDM_CHIUDI_PROGETTO
            glifo = &hE711
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_SALVA
            glifo = &hE74E
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_SALVACOME
            glifo = &hE792
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_SALVA_TUTTO
            glifo = &hEA35
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_NUOVO_FILE
            glifo = &hE8A5
            tinta = BGR(&h4A, &h7F, &hB5)
        Case IDM_CHIUDI_SCHEDA
            glifo = &hE711
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_ESPORTA_PROG
            glifo = &hE8DE
            tinta = BGR(&h00, &h89, &h7B)
        Case IDM_ESPORTA_LST
            glifo = &hE943
            tinta = BGR(&h7B, &h3F, &hB5)
        Case IDM_PDF
            glifo = &hE8A5
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_STAMPA
            glifo = &hE749
            tinta = BGR(&h5A, &h62, &h70)
        Case IDM_ESCI
            glifo = &hE7E8
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_ANNULLA
            glifo = &hE7A7
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_RIPETI
            glifo = &hE7A6
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_TAGLIA
            glifo = &hE8C6
            tinta = BGR(&hD9, &h48, &h0F)
        Case IDM_COPIA
            glifo = &hE8C8
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_INCOLLA
            glifo = &hE77F
            tinta = BGR(&hA0, &h66, &h2B)
        Case IDM_SELTUTTO
            glifo = &hE8B3
            tinta = BGR(&h00, &h89, &h7B)
        Case IDM_CERCA
            glifo = &hE721
            tinta = BGR(&h3B, &h5B, &h8C)
        Case IDM_CERCA_SUCC
            glifo = &hE72A
            tinta = BGR(&h3B, &h5B, &h8C)
        Case IDM_CERCA_PREC
            glifo = &hE72B
            tinta = BGR(&h3B, &h5B, &h8C)
        Case IDM_COMMENTA
            glifo = &hE90A
            tinta = BGR(&h2E, &h9E, &h48)
        Case IDM_FORMATTA
            glifo = &hE8E4
            tinta = BGR(&h7B, &h3F, &hB5)
        Case IDM_FORMATTA_KR
            glifo = &hE8E4
            tinta = BGR(&h7B, &h3F, &hB5)
        Case IDM_COMPLETA
            glifo = &hE945
            tinta = BGR(&hE3, &hA2, &h1A)
        Case IDM_DEFINIZIONE
            glifo = &hE8AD
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_RINOMINA
            glifo = &hE8AC
            tinta = BGR(&h00, &h89, &h7B)
        Case IDM_SEGNALIBRO
            glifo = &hE8A4
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_SEGN_SUCC
            glifo = &hE72A
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_SEGN_PREC
            glifo = &hE72B
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_MACRO
            glifo = &hE943
            tinta = BGR(&h7B, &h3F, &hB5)
        Case IDM_VISTA_LATERALE
            glifo = &hE8A0
            tinta = BGR(&h3B, &h5B, &h8C)
        Case IDM_VISTA_PROBLEMI
            glifo = &hE7BA
            tinta = BGR(&hE0, &h7B, &h00)
        Case IDM_PIEGA_TUTTO
            glifo = &hE70E
            tinta = BGR(&h3B, &h5B, &h8C)
        Case IDM_ESPANDI_TUTTO
            glifo = &hE70D
            tinta = BGR(&h3B, &h5B, &h8C)
        Case IDM_COMPILA
            glifo = &hE73E
            tinta = BGR(&h2E, &h9E, &h48)
        Case IDM_CARICA
            glifo = &hE898
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_ERRSUCC
            glifo = &hE783
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_LOG
            glifo = &hE9F9
            tinta = BGR(&h5A, &h62, &h70)
        Case IDM_REGISTRO_LSP
            glifo = &hE7C3
            tinta = BGR(&h5A, &h62, &h70)
        Case IDM_LIB_GESTORE
            glifo = &hE8F1
            tinta = BGR(&hA0, &h66, &h2B)
        Case IDM_LIB_ZIP
            glifo = &hE7B8
            tinta = BGR(&hE3, &hA2, &h1A)
        Case IDM_LIB_CARTELLA
            glifo = &hE838
            tinta = BGR(&hE3, &hA2, &h1A)
        Case IDM_CONFIG_PIN
            glifo = &hE8A9
            tinta = BGR(&h2E, &h9E, &h48)
        Case IDM_ANALIZZATORE
            glifo = &hE9D9
            tinta = BGR(&h00, &h89, &h7B)
        Case IDM_CPPCHECK
            glifo = &hE9D5
            tinta = BGR(&h2E, &h9E, &h48)
        Case IDM_TERMINALE
            glifo = &hE756
            tinta = BGR(&h33, &h3A, &h44)
        Case IDM_PROGRAMMA_FILE
            glifo = &hE88E
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_PLOTTER
            glifo = &hE9D2
            tinta = BGR(&hE0, &h7B, &h00)
        Case IDM_SIMULATORE
            glifo = &hE768
            tinta = BGR(&h2E, &h9E, &h48)
        Case IDM_MAPPA
            glifo = &hE707
            tinta = BGR(&hC4, &h2B, &h1C)
        Case IDM_SETUP
            glifo = &hE713
            tinta = BGR(&h5A, &h62, &h70)
        Case IDM_SETUP_COMP
            glifo = &hE90F
            tinta = BGR(&h5A, &h62, &h70)
        Case IDM_INFO_PROG
            glifo = &hE946
            tinta = BGR(&h1E, &h6F, &hD9)
        Case IDM_INFO_HW
            glifo = &hE7F4
            tinta = BGR(&h3B, &h5B, &h8C)
    End Select
    Return glifo
End Function

Function MiNomeCarattere() As String
    If mniCercato Then
        Return mniCarattere
    End If
    mniCercato = True
    Dim hdc As HDC = CreateCompatibleDC(NULL)
    Dim nomi(0 To 1) As String = {"Segoe Fluent Icons", "Segoe MDL2 Assets"}
    For k As Long = 0 To 1
        Dim f As HFONT = CreateFont(-16, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, ANTIALIASED_QUALITY, 0, StrPtr(nomi(k)))
        Dim vecchio As HGDIOBJ = SelectObject(hdc, f)
        Dim nome As ZString * 64
        GetTextFace(hdc, 64, @nome)
        SelectObject(hdc, vecchio)
        DeleteObject(f)
        If LCase(nome) = LCase(nomi(k)) Then
            mniCarattere = nomi(k)
            Exit For
        End If
    Next
    DeleteDC(hdc)
    MiRegistra("carattere delle icone: " & IIf(mniCarattere = "", "nessuno trovato (Segoe Fluent Icons e Segoe MDL2 Assets mancano)", mniCarattere) & ", lato icona " & GetSystemMetrics(SM_CXSMICON) & " pixel")
    Return mniCarattere
End Function

Function MiCanale(ByVal v As Double) As Long
    If v < 0 Then
        Return 0
    End If
    If v > 255 Then
        Return 255
    End If
    Return CLng(v)
End Function

Function MiCreaBitmap(ByVal glifo As Long, ByVal tinta As Long) As HBITMAP
    Dim lato As Long = GetSystemMetrics(SM_CXSMICON)
    If lato < 12 Then
        lato = 16
    End If
    Const SOV = 4
    Dim grande As Long = lato * SOV
    Dim bi As BITMAPINFO
    bi.bmiHeader.biSize = SizeOf(BITMAPINFOHEADER)
    bi.bmiHeader.biWidth = grande
    bi.bmiHeader.biHeight = -grande
    bi.bmiHeader.biPlanes = 1
    bi.bmiHeader.biBitCount = 32
    bi.bmiHeader.biCompression = BI_RGB
    Dim hdc As HDC = CreateCompatibleDC(NULL)
    Dim pg As ULong Ptr
    Dim bmG As HBITMAP = CreateDIBSection(hdc, @bi, DIB_RGB_COLORS, Cast(Any Ptr Ptr, @pg), NULL, 0)
    If bmG = NULL Then
        DeleteDC(hdc)
        Return NULL
    End If
    Dim vecchioB As HGDIOBJ = SelectObject(hdc, bmG)
    Dim f As HFONT = CreateFont(-grande, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, ANTIALIASED_QUALITY, 0, StrPtr(mniCarattere))
    Dim vecchioF As HGDIOBJ = SelectObject(hdc, f)
    Dim wc As WString * 2
    wc[0] = glifo
    wc[1] = 0
    Dim indice As WORD = 0
    Dim esiste As Boolean = CBool(GetGlyphIndicesW(hdc, @wc, 1, @indice, GGI_MARK_NONEXISTING_GLYPHS) = 1 AndAlso indice <> &hFFFF)
    Dim cop(0 To lato - 1, 0 To lato - 1) As Double
    If esiste Then
        SetBkMode(hdc, TRANSPARENT)
        SetTextColor(hdc, BGR(255, 255, 255))
        Dim r As RECT
        r.left = 0
        r.top = 0
        r.right = grande
        r.bottom = grande
        DrawTextW(hdc, @wc, 1, @r, DT_CENTER Or DT_VCENTER Or DT_SINGLELINE Or DT_NOPREFIX)
        GdiFlush()
        For y As Long = 0 To lato - 1
            For x As Long = 0 To lato - 1
                Dim somma As Long = 0
                For sy As Long = 0 To SOV - 1
                    For sx As Long = 0 To SOV - 1
                        somma += (pg[(y * SOV + sy) * grande + x * SOV + sx] Shr 8) And 255
                    Next
                Next
                cop(x, y) = somma / (255.0 * SOV * SOV)
            Next
        Next
    End If
    SelectObject(hdc, vecchioF)
    DeleteObject(f)
    SelectObject(hdc, vecchioB)
    DeleteObject(bmG)
    Dim copertura As Double = 0
    For y As Long = 0 To lato - 1
        For x As Long = 0 To lato - 1
            copertura += cop(x, y)
        Next
    Next
    MiRegistra("glifo &h" & Hex(glifo) & ": " & IIf(esiste, "presente nel carattere, pixel coperti " & Str(CLng(copertura)), "ASSENTE nel carattere"))
    If esiste = False Then
        DeleteDC(hdc)
        Return NULL
    End If
    bi.bmiHeader.biWidth = lato
    bi.bmiHeader.biHeight = lato
    Dim po As ULong Ptr
    Dim bm As HBITMAP = CreateDIBSection(hdc, @bi, DIB_RGB_COLORS, Cast(Any Ptr Ptr, @po), NULL, 0)
    DeleteDC(hdc)
    If bm = NULL Then
        Return NULL
    End If
    Dim cr As Double = tinta And 255
    Dim cg As Double = (tinta Shr 8) And 255
    Dim cb As Double = (tinta Shr 16) And 255
    For y As Long = 0 To lato - 1
        Dim t As Double = y / (lato - 1)
        Dim alto As Double = 0.55 * (1 - t)
        Dim basso As Double = 0.3 * t
        For x As Long = 0 To lato - 1
            Dim a As Double = cop(x, y)
            Dim su As Double = IIf(y > 0, cop(x, IIf(y > 0, y - 1, 0)), 0.0)
            Dim giu As Double = IIf(y < lato - 1, cop(x, IIf(y < lato - 1, y + 1, y)), 0.0)
            Dim luce As Double = alto + 0.45 * IIf(a - su > 0, a - su, 0.0)
            Dim buio As Double = basso + 0.3 * IIf(a - giu > 0, a - giu, 0.0)
            Dim rr As Double = cr + (255 - cr) * luce - cr * buio
            Dim rg As Double = cg + (255 - cg) * luce - cg * buio
            Dim rb As Double = cb + (255 - cb) * luce - cb * buio
            Dim om As Double = 0
            Dim no As Long = 0
            For dy As Long = -1 To 1
                For dx As Long = -1 To 1
                    Dim qx As Long = x - 1 + dx
                    Dim qy As Long = y - 1 + dy
                    If qx >= 0 AndAlso qy >= 0 AndAlso qx < lato AndAlso qy < lato Then
                        om += cop(qx, qy)
                    End If
                    no += 1
                Next
            Next
            Dim ombra As Double = 0.45 * om / no
            Dim af As Double = a + ombra * (1 - a)
            Dim pa As Long = MiCanale(af * 255)
            Dim pr As Long = MiCanale(rr * a)
            Dim pgv As Long = MiCanale(rg * a)
            Dim pb As Long = MiCanale(rb * a)
            po[(lato - 1 - y) * lato + x] = (CULng(pa) Shl 24) Or (CULng(pr) Shl 16) Or (CULng(pgv) Shl 8) Or CULng(pb)
        Next
    Next
    Return bm
End Function

Function MiBitmap(ByVal glifo As Long, ByVal tinta As Long) As HBITMAP
    For k As Long = 0 To mniN - 1
        If mniChiave(k) = glifo AndAlso mniColore(k) = tinta Then
            Return mniBitmap(k)
        End If
    Next
    If mniN >= MNI_MAX Then
        Return NULL
    End If
    Dim bm As HBITMAP = MiCreaBitmap(glifo, tinta)
    mniChiave(mniN) = glifo
    mniColore(mniN) = tinta
    mniBitmap(mniN) = bm
    mniN += 1
    Return bm
End Function

Type MiDatiBitmap
    larghezza As ULong
    altezza As ULong
    passo As Long
    formato As Long
    pixel As Any Ptr
    riservato As UINT_PTR
End Type
Type MiRettangolo
    x As Long
    y As Long
    w As Long
    h As Long
End Type
Type TMiAvvia As Function stdcall (ByVal gettone As ULONG_PTR Ptr, ByVal ingresso As Any Ptr, ByVal uscita As Any Ptr) As Long
Type TMiDaFile As Function stdcall (ByVal nomeW As WString Ptr, ByVal immagine As Any Ptr Ptr) As Long
Type TMiMisura As Function stdcall (ByVal immagine As Any Ptr, ByVal valore As ULong Ptr) As Long
Type TMiBlocca As Function stdcall (ByVal immagine As Any Ptr, ByVal rett As MiRettangolo Ptr, ByVal modo As ULong, ByVal formato As Long, ByVal dati As MiDatiBitmap Ptr) As Long
Type TMiSblocca As Function stdcall (ByVal immagine As Any Ptr, ByVal dati As MiDatiBitmap Ptr) As Long
Type TMiLibera As Function stdcall (ByVal immagine As Any Ptr) As Long

Dim Shared mniGdip As HMODULE
Dim Shared mniGdipPronto As Boolean
Dim Shared mniGdipProvato As Boolean
Dim Shared mniDaFile As TMiDaFile
Dim Shared mniLarghezza As TMiMisura
Dim Shared mniAltezza As TMiMisura
Dim Shared mniBlocca As TMiBlocca
Dim Shared mniSblocca As TMiSblocca
Dim Shared mniLibera As TMiLibera
Dim Shared mniPngN As Long
Dim Shared mniPngNome(0 To MNI_MAX - 1) As String
Dim Shared mniPngBitmap(0 To MNI_MAX - 1) As HBITMAP

Function MiFile(ByVal id As Long) As String
    Select Case id
        Case IDM_NUOVO
            Return "folder_new"
        Case IDM_APRI
            Return "folder_yellow"
        Case IDM_SCHEDE
            Return "hardware"
        Case IDM_ESEMPI
            Return "contents"
        Case IDM_CHIUDI_PROGETTO
            Return "fileclose"
        Case IDM_SALVA
            Return "filesave"
        Case IDM_SALVACOME
            Return "filesaveas"
        Case IDM_SALVA_TUTTO
            Return "save_all"
        Case IDM_NUOVO_FILE
            Return "filenew"
        Case IDM_CHIUDI_SCHEDA
            Return "tab_remove"
        Case IDM_ESPORTA_PROG
            Return "fileexport"
        Case IDM_ESPORTA_LST
            Return "source_s"
        Case IDM_PDF
            Return "pdf"
        Case IDM_STAMPA
            Return "fileprint"
        Case IDM_ESCI
            Return "exit"
        Case IDM_ANNULLA
            Return "undo"
        Case IDM_RIPETI
            Return "redo"
        Case IDM_TAGLIA
            Return "editcut"
        Case IDM_COPIA
            Return "editcopy"
        Case IDM_INCOLLA
            Return "editpaste"
        Case IDM_SELTUTTO
            Return "select"
        Case IDM_CERCA
            Return "find"
        Case IDM_CERCA_SUCC
            Return "next"
        Case IDM_CERCA_PREC
            Return "previous"
        Case IDM_COMMENTA
            Return "comment"
        Case IDM_FORMATTA
            Return "text_left"
        Case IDM_FORMATTA_KR
            Return "text_left"
        Case IDM_COMPLETA
            Return "completion"
        Case IDM_DEFINIZIONE
            Return "goto"
        Case IDM_RINOMINA
            Return "edit"
        Case IDM_SEGNALIBRO
            Return "bookmark"
        Case IDM_SEGN_SUCC
            Return "2downarrow"
        Case IDM_SEGN_PREC
            Return "2uparrow"
        Case IDM_MACRO
            Return "source_h"
        Case IDM_VISTA_LATERALE
            Return "view_left_right"
        Case IDM_VISTA_PROBLEMI
            Return "messagebox_warning"
        Case IDM_PIEGA_TUTTO
            Return "1downarrow"
        Case IDM_ESPANDI_TUTTO
            Return "1uparrow"
        Case IDM_COMPILA
            Return "apply"
        Case IDM_CARICA
            Return "up"
        Case IDM_ERRSUCC
            Return "messagebox_critical"
        Case IDM_LOG
            Return "toggle_log"
        Case IDM_REGISTRO_LSP
            Return "log"
        Case IDM_LIB_GESTORE
            Return "package"
        Case IDM_LIB_ZIP
            Return "zip"
        Case IDM_LIB_CARTELLA
            Return "folder_yellow"
        Case IDM_CONFIG_PIN
            Return "kcmpci"
        Case IDM_ANALIZZATORE
            Return "oscilloscope"
        Case IDM_CPPCHECK
            Return "spellcheck"
        Case IDM_TERMINALE
            Return "terminal"
        Case IDM_PROGRAMMA_FILE
            Return "kcmprocessor"
        Case IDM_PLOTTER
            Return "chart"
        Case IDM_SIMULATORE
            Return "player_play"
        Case IDM_MAPPA
            Return "network"
        Case IDM_SETUP
            Return "gear"
        Case IDM_SETUP_COMP
            Return "advancedsettings"
        Case IDM_INFO_PROG
            Return "info"
        Case IDM_INFO_HW
            Return "hwinfo"
    End Select
    Return ""
End Function

Function MiGdipPronto() As Boolean
    If mniGdipProvato Then
        Return mniGdipPronto
    End If
    mniGdipProvato = True
    mniGdip = LoadLibrary("gdiplus.dll")
    If mniGdip = NULL Then
        MiRegistra("gdiplus.dll non caricata: uso i simboli del carattere")
        Return False
    End If
    Dim avvia As TMiAvvia = Cast(TMiAvvia, GetProcAddress(mniGdip, "GdiplusStartup"))
    mniDaFile = Cast(TMiDaFile, GetProcAddress(mniGdip, "GdipCreateBitmapFromFile"))
    mniLarghezza = Cast(TMiMisura, GetProcAddress(mniGdip, "GdipGetImageWidth"))
    mniAltezza = Cast(TMiMisura, GetProcAddress(mniGdip, "GdipGetImageHeight"))
    mniBlocca = Cast(TMiBlocca, GetProcAddress(mniGdip, "GdipBitmapLockBits"))
    mniSblocca = Cast(TMiSblocca, GetProcAddress(mniGdip, "GdipBitmapUnlockBits"))
    mniLibera = Cast(TMiLibera, GetProcAddress(mniGdip, "GdipDisposeImage"))
    If avvia = 0 OrElse mniDaFile = 0 OrElse mniLarghezza = 0 OrElse mniAltezza = 0 OrElse mniBlocca = 0 OrElse mniSblocca = 0 OrElse mniLibera = 0 Then
        MiRegistra("gdiplus.dll senza le funzioni necessarie: uso i simboli del carattere")
        Return False
    End If
    Dim ingresso As IngressoGdiplus
    ingresso.versione = 1
    Dim gettone As ULONG_PTR = 0
    Dim esito As Long = avvia(@gettone, @ingresso, NULL)
    If esito <> 0 Then
        MiRegistra("GdiplusStartup fallita, codice " & esito & ": uso i simboli del carattere")
        Return False
    End If
    mniGdipPronto = True
    Return True
End Function

Function MiCaricaPng(ByRef percorso As String) As HBITMAP
    If FileExists(percorso) = 0 OrElse MiGdipPronto() = False Then
        Return NULL
    End If
    Dim nomeW As WString * 600 = percorso
    Dim immagine As Any Ptr = NULL
    Dim esito As Long = mniDaFile(@nomeW, @immagine)
    If esito <> 0 OrElse immagine = NULL Then
        MiRegistra("PNG non leggibile (codice GDI+ " & esito & "): " & percorso)
        Return NULL
    End If
    Dim w As ULong
    Dim h As ULong
    mniLarghezza(immagine, @w)
    mniAltezza(immagine, @h)
    Dim rett As MiRettangolo
    rett.w = w
    rett.h = h
    Dim dati As MiDatiBitmap
    Dim bm As HBITMAP = NULL
    esito = mniBlocca(immagine, @rett, 1, &h000E200B, @dati)
    If esito = 0 Then
        Dim bi As BITMAPINFO
        bi.bmiHeader.biSize = SizeOf(BITMAPINFOHEADER)
        bi.bmiHeader.biWidth = w
        bi.bmiHeader.biHeight = h
        bi.bmiHeader.biPlanes = 1
        bi.bmiHeader.biBitCount = 32
        bi.bmiHeader.biCompression = BI_RGB
        Dim po As ULong Ptr
        bm = CreateDIBSection(NULL, @bi, DIB_RGB_COLORS, Cast(Any Ptr Ptr, @po), NULL, 0)
        If bm <> NULL Then
            For y As Long = 0 To h - 1
                Dim riga As ULong Ptr = Cast(ULong Ptr, Cast(UByte Ptr, dati.pixel) + y * dati.passo)
                For x As Long = 0 To w - 1
                    po[(h - 1 - y) * w + x] = riga[x]
                Next
            Next
        End If
        mniSblocca(immagine, @dati)
    Else
        MiRegistra("PNG non decodificato (codice GDI+ " & esito & "): " & percorso)
    End If
    mniLibera(immagine)
    Return bm
End Function

Function MiBitmapPng(ByRef nome As String) As HBITMAP
    For k As Long = 0 To mniPngN - 1
        If mniPngNome(k) = nome Then
            Return mniPngBitmap(k)
        End If
    Next
    If mniPngN >= MNI_MAX Then
        Return NULL
    End If
    Dim lato As Long = GetSystemMetrics(SM_CXSMICON)
    Dim bm As HBITMAP = NULL
    If lato >= 32 Then
        bm = MiCaricaPng(ExePath() & "\icone\32\" & nome & ".png")
    End If
    If bm = NULL Then
        bm = MiCaricaPng(ExePath() & "\icone\16\" & nome & ".png")
    End If
    MiRegistra("icona " & nome & ".png: " & IIf(bm <> NULL, "caricata", "non trovata in " & ExePath() & "\icone"))
    mniPngNome(mniPngN) = nome
    mniPngBitmap(mniPngN) = bm
    mniPngN += 1
    Return bm
End Function

Sub MenuIcone(ByVal menu As HMENU)
    If menu = NULL Then
        Exit Sub
    End If
    MiNomeCarattere()
    Dim n As Long = GetMenuItemCount(menu)
    For i As Long = 0 To n - 1
        Dim sotto As HMENU = GetSubMenu(menu, i)
        If sotto <> NULL Then
            MenuIcone(sotto)
            Continue For
        End If
        Dim id As Long = GetMenuItemID(menu, i)
        Dim tinta As Long
        Dim glifo As Long = MiGlifo(id, tinta)
        Dim png As String = MiFile(id)
        Dim bm As HBITMAP = NULL
        If png <> "" Then
            bm = MiBitmapPng(png)
        End If
        If bm = NULL AndAlso glifo <> 0 AndAlso mniCarattere <> "" Then
            bm = MiBitmap(glifo, tinta)
        End If
        If png <> "" OrElse glifo <> 0 Then
            If bm <> NULL Then
                Dim mii As MENUITEMINFO
                mii.cbSize = SizeOf(MENUITEMINFO)
                mii.fMask = MIIM_BITMAP
                mii.hbmpItem = bm
                If SetMenuItemInfo(menu, i, TRUE, @mii) = 0 Then
                    MiRegistra("voce " & id & ": SetMenuItemInfo fallita, errore di Windows " & GetLastError())
                Else
                    MiRegistra("voce " & id & ": icona assegnata (" & IIf(png <> "" AndAlso MiBitmapPng(png) = bm, png & ".png", "simbolo &h" & Hex(glifo)) & ")")
                End If
            Else
                MiRegistra("voce " & id & ": nessuna icona disponibile")
            End If
        End If
    Next
End Sub

Sub MiChiudiRegistro()
    If mniRegistro <> 0 Then
        Close #mniRegistro
        mniRegistro = 0
    End If
    mniRegistroFatto = True
End Sub
