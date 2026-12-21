
#ifndef __SCINTILLA_BI__
#define __SCINTILLA_BI__

#define SCI_GETLENGTH             2006
#define SCI_GETCURRENTPOS         2008
#define SCI_SETSAVEPOINT          2014
#define SCI_GOTOPOS               2025
#define SCI_SETTABWIDTH           2036
#define SCI_SETCODEPAGE           2037
#define SCI_STYLECLEARALL         2050
#define SCI_STYLESETFORE          2051
#define SCI_STYLESETBACK          2052
#define SCI_STYLESETBOLD          2053
#define SCI_STYLESETITALIC        2054
#define SCI_STYLESETSIZE          2055
#define SCI_STYLESETFONT          2056
#define SCI_SETCARETLINEVISIBLE   2096
#define SCI_SETCARETLINEBACK      2098
#define SCI_SETINDENT             2122
#define SCI_SETUSETABS            2124
#define SCI_SETLINEINDENTATION    2126
#define SCI_GETLINEINDENTATION    2127
#define SCI_GETLINEINDENTPOSITION 2128
#define SCI_GETCOLUMN             2129
#define SCI_GETMODIFY             2159
#define SCI_LINEFROMPOSITION      2166
#define SCI_EMPTYUNDOBUFFER       2175
#define SCI_SETTEXT               2181
#define SCI_GETTEXT               2182
#define SCI_SETMARGINTYPEN        2240
#define SCI_SETMARGINWIDTHN       2242
#define SCI_TEXTWIDTH             2276
#define SCI_SETKEYWORDS           4005
#define SCI_SETILEXER             4033

#define STYLE_DEFAULT             32
#define STYLE_LINENUMBER          33

#define SC_MARGIN_SYMBOL          0
#define SC_MARGIN_NUMBER          1

#define SC_CP_UTF8                65001

#define SCN_CHARADDED             2001
#define SCN_SAVEPOINTREACHED      2002
#define SCN_SAVEPOINTLEFT         2003
#define SCN_UPDATEUI              2007

#define SCE_C_DEFAULT             0
#define SCE_C_COMMENT             1
#define SCE_C_COMMENTLINE         2
#define SCE_C_COMMENTDOC          3
#define SCE_C_NUMBER              4
#define SCE_C_WORD                5
#define SCE_C_STRING              6
#define SCE_C_CHARACTER           7
#define SCE_C_PREPROCESSOR        9
#define SCE_C_OPERATOR            10
#define SCE_C_IDENTIFIER          11
#define SCE_C_WORD2               16

Type SCNotifyBase
    nmhdr     As NMHDR
    position  As Integer
    ch        As Long
    modifiers As Long
End Type

Type TCreateLexer As Function stdcall (ByVal nome As ZString Ptr) As Any Ptr

#endif
