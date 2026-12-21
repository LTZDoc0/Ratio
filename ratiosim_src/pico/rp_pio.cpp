#include "rp_perif.h"
#include "rp2040.h"

Pio::Pio(Rp2040 *c, int n) : numero(n), chip(c)
{
    reset();
}

void Pio::reset()
{
    for (int s = 0; s < 4; s++)
    {
        sm[s] = Sm();
    }
    for (int i = 0; i < 32; i++)
    {
        memoria[i] = 0;
    }
    ctrl = 0;
    irq = 0;
    fdebug = 0;
    inSyncBypass = 0;
    inte[0] = inte[1] = 0;
    intf[0] = intf[1] = 0;
    uscite = 0;
    direzioni = 0;
    ultimeUscite = 0;
    ultimeDirezioni = 0;
}

int Pio::capTx(int s) const
{
    uint32_t sc = sm[s].shiftctrl;
    if (sc & (1u << 30))
    {
        return 8;
    }
    if (sc & (1u << 31))
    {
        return 0;
    }
    return 4;
}

int Pio::capRx(int s) const
{
    uint32_t sc = sm[s].shiftctrl;
    if (sc & (1u << 31))
    {
        return 8;
    }
    if (sc & (1u << 30))
    {
        return 0;
    }
    return 4;
}

uint32_t Pio::intr() const
{
    uint32_t v = 0;
    for (int s = 0; s < 4; s++)
    {
        if (!sm[s].rx.empty())
        {
            v |= 1u << s;
        }
        if ((int)sm[s].tx.size() < capTx(s))
        {
            v |= 1u << (4 + s);
        }
    }
    v |= (irq & 0xf) << 8;
    return v;
}

void Pio::aggiornaIrq()
{
    uint32_t i = intr();
    int base = numero == 0 ? IRQ_PIO0_0 : (numero == 1 ? IRQ_PIO1_0 : IRQ_PIO2_0);
    chip->impostaIrq(base, ((i & inte[0]) | intf[0]) != 0);
    chip->impostaIrq(base + 1, ((i & inte[1]) | intf[1]) != 0);
}

bool Pio::dreqTx(int s) const
{
    return (int)sm[s].tx.size() < capTx(s);
}

bool Pio::dreqRx(int s) const
{
    return !sm[s].rx.empty();
}

void Pio::dmaScrittoTx(int s, uint32_t v)
{
    if ((int)sm[s].tx.size() < capTx(s))
    {
        sm[s].tx.push_back(v);
    }
}

uint32_t Pio::dmaLettoRx(int s)
{
    if (sm[s].rx.empty())
    {
        return 0;
    }
    uint32_t v = sm[s].rx.front();
    sm[s].rx.pop_front();
    return v;
}

void Pio::riavvia(int s)
{
    Sm &m = sm[s];
    m.isrConta = 0;
    m.osrConta = 32;
    m.ritardo = 0;
    m.stallo = false;
    m.forzato = false;
    m.sidesetFatto = false;
}

uint32_t Pio::statoFifo(int s) const
{
    uint32_t v = 0;
    const Sm &m = sm[s];
    if ((int)m.rx.size() >= capRx(s))
    {
        v |= 1u << s;
    }
    if (m.rx.empty())
    {
        v |= 1u << (8 + s);
    }
    if ((int)m.tx.size() >= capTx(s))
    {
        v |= 1u << (16 + s);
    }
    if (m.tx.empty())
    {
        v |= 1u << (24 + s);
    }
    return v;
}

uint32_t Pio::leggi(uint32_t off)
{
    if (off >= 0x048 && off < 0x0c8)
    {
        return memoria[(off - 0x048) / 4];
    }
    if (off >= 0x0c8 && off < 0x128)
    {
        int s = (int)((off - 0x0c8) / 0x18);
        uint32_t r = (off - 0x0c8) % 0x18;
        Sm &m = sm[s];
        switch (r)
        {
            case 0x00:
                return m.clkdiv;
            case 0x04:
                return m.execctrl | (m.stallo ? 0x80000000u : 0);
            case 0x08:
                return m.shiftctrl;
            case 0x0c:
                return m.pc;
            case 0x10:
                return memoria[m.pc & 31];
            case 0x14:
                return m.pinctrl;
        }
        return 0;
    }
    switch (off)
    {
        case 0x000:
            return ctrl & 0xf;
        case 0x004:
        {
            uint32_t v = 0;
            for (int s = 0; s < 4; s++)
            {
                v |= statoFifo(s);
            }
            return v;
        }
        case 0x008:
            return fdebug;
        case 0x00c:
        {
            uint32_t v = 0;
            for (int s = 0; s < 4; s++)
            {
                v |= ((uint32_t)sm[s].tx.size() & 0xf) << (8 * s);
                v |= ((uint32_t)sm[s].rx.size() & 0xf) << (8 * s + 4);
            }
            return v;
        }
        case 0x010:
        case 0x014:
        case 0x018:
        case 0x01c:
            return 0;
        case 0x020:
        case 0x024:
        case 0x028:
        case 0x02c:
        {
            int s = (int)((off - 0x020) / 4);
            if (sm[s].rx.empty())
            {
                fdebug |= 1u << (8 + s);
                return 0;
            }
            uint32_t v = sm[s].rx.front();
            sm[s].rx.pop_front();
            aggiornaIrq();
            return v;
        }
        case 0x030:
            return irq;
        case 0x038:
            return inSyncBypass;
        case 0x03c:
            return uscite;
        case 0x040:
            return direzioni;
        case 0x044:
            return 0x00200404u;
        case 0x128:
            return intr();
        case 0x12c:
            return inte[0];
        case 0x130:
            return intf[0];
        case 0x134:
            return (intr() & inte[0]) | intf[0];
        case 0x138:
            return inte[1];
        case 0x13c:
            return intf[1];
        case 0x140:
            return (intr() & inte[1]) | intf[1];
    }
    return 0;
}

void Pio::scrivi(uint32_t off, uint32_t v, uint32_t grezzo)
{
    if (off >= 0x048 && off < 0x0c8)
    {
        memoria[(off - 0x048) / 4] = (uint16_t)v;
        return;
    }
    if (off >= 0x0c8 && off < 0x128)
    {
        int s = (int)((off - 0x0c8) / 0x18);
        uint32_t r = (off - 0x0c8) % 0x18;
        Sm &m = sm[s];
        switch (r)
        {
            case 0x00:
                m.clkdiv = v & 0xffffff00u;
                break;
            case 0x04:
                m.execctrl = v & 0x7fffffffu;
                break;
            case 0x08:
                if ((m.shiftctrl ^ v) & 0xc0000000u)
                {
                    m.tx.clear();
                    m.rx.clear();
                }
                m.shiftctrl = v & 0xffff0000u;
                break;
            case 0x10:
                m.forzato = true;
                m.istrForzata = (uint16_t)v;
                m.stallo = false;
                m.ritardo = 0;
                m.sidesetFatto = false;
                if (!((ctrl >> s) & 1))
                {
                    m.forzato = false;
                    eseguiIstr(s, (uint16_t)v, false);
                    uint32_t mask = 0xffffffffu;
                    chip->pioCambiato(numero, mask, chip->ora());
                }
                break;
            case 0x14:
                m.pinctrl = v;
                break;
        }
        return;
    }
    switch (off)
    {
        case 0x000:
            for (int s = 0; s < 4; s++)
            {
                if ((v >> (4 + s)) & 1)
                {
                    riavvia(s);
                }
                if ((v >> (8 + s)) & 1)
                {
                    sm[s].fase = 0;
                }
            }
            ctrl = v & 0xf;
            break;
        case 0x008:
            fdebug &= ~grezzo;
            break;
        case 0x010:
        case 0x014:
        case 0x018:
        case 0x01c:
        {
            int s = (int)((off - 0x010) / 4);
            if ((int)sm[s].tx.size() < capTx(s))
            {
                sm[s].tx.push_back(v);
            }
            else
            {
                fdebug |= 1u << (16 + s);
            }
            break;
        }
        case 0x030:
            irq &= ~(grezzo & 0xff);
            break;
        case 0x034:
            irq |= v & 0xff;
            break;
        case 0x038:
            inSyncBypass = v;
            break;
        case 0x12c:
            inte[0] = v & 0xfff;
            break;
        case 0x130:
            intf[0] = v & 0xfff;
            break;
        case 0x138:
            inte[1] = v & 0xfff;
            break;
        case 0x13c:
            intf[1] = v & 0xfff;
            break;
    }
    aggiornaIrq();
}

int Pio::indiceIrq(int s, int idx) const
{
    if ((idx & 0x18) == 0x10)
    {
        return (idx & 4) | (((idx & 3) + s) & 3);
    }
    return idx & 7;
}

void Pio::scriviPin(int s, uint32_t base, int conta, uint32_t valore, bool dir)
{
    (void)s;
    for (int i = 0; i < conta; i++)
    {
        uint32_t p = (base + (uint32_t)i) & 31;
        uint32_t b = (valore >> i) & 1;
        if (dir)
        {
            direzioni = (direzioni & ~(1u << p)) | (b << p);
        }
        else
        {
            uscite = (uscite & ~(1u << p)) | (b << p);
        }
    }
}

uint32_t Pio::leggiPin(int s)
{
    uint32_t base = (sm[s].pinctrl >> 15) & 31;
    uint32_t in = (uint32_t)(chip->ingressi() >> baseGpio);
    if (base == 0)
    {
        return in;
    }
    return (in >> base) | (in << (32 - base));
}

void Pio::applicaSideset(int s, uint16_t istr)
{
    Sm &m = sm[s];
    int nSide = (int)((m.pinctrl >> 29) & 7);
    if (nSide == 0)
    {
        return;
    }
    bool opz = (m.execctrl >> 30) & 1;
    int campo = (istr >> 8) & 0x1f;
    int bitAlti = campo >> (5 - nSide);
    int nValore = nSide;
    if (opz)
    {
        if (!((bitAlti >> (nSide - 1)) & 1))
        {
            return;
        }
        nValore = nSide - 1;
    }
    uint32_t valore = (uint32_t)bitAlti & ((1u << nValore) - 1);
    uint32_t base = (m.pinctrl >> 10) & 31;
    bool dir = (m.execctrl >> 29) & 1;
    scriviPin(s, base, nValore, valore, dir);
}

bool Pio::eseguiIstr(int s, uint16_t istr, bool avanza)
{
    Sm &m = sm[s];
    int op = istr >> 13;
    int arg1 = (istr >> 5) & 7;
    int arg2 = istr & 0x1f;
    uint32_t sc = m.shiftctrl;
    int pullSoglia = (int)((sc >> 25) & 31);
    if (pullSoglia == 0)
    {
        pullSoglia = 32;
    }
    int pushSoglia = (int)((sc >> 20) & 31);
    if (pushSoglia == 0)
    {
        pushSoglia = 32;
    }
    bool outDestra = (sc >> 19) & 1;
    bool inDestra = (sc >> 18) & 1;
    bool autopull = (sc >> 17) & 1;
    bool autopush = (sc >> 16) & 1;
    uint32_t prossimo = (m.pc + 1) & 31;
    uint32_t wrapTop = (m.execctrl >> 12) & 31;
    uint32_t wrapBottom = (m.execctrl >> 7) & 31;
    if (m.pc == wrapTop)
    {
        prossimo = wrapBottom;
    }
    bool salto = false;
    switch (op)
    {
        case 0:
        {
            bool cond = false;
            switch (arg1)
            {
                case 0:
                    cond = true;
                    break;
                case 1:
                    cond = m.x == 0;
                    break;
                case 2:
                    cond = m.x != 0;
                    m.x--;
                    break;
                case 3:
                    cond = m.y == 0;
                    break;
                case 4:
                    cond = m.y != 0;
                    m.y--;
                    break;
                case 5:
                    cond = m.x != m.y;
                    break;
                case 6:
                {
                    int pin = (int)((m.execctrl >> 24) & 31);
                    cond = (((uint32_t)(chip->ingressi() >> baseGpio) >> pin) & 1) != 0;
                    break;
                }
                case 7:
                    cond = m.osrConta < pullSoglia;
                    break;
            }
            if (cond)
            {
                m.pc = (uint32_t)arg2;
                salto = true;
            }
            break;
        }
        case 1:
        {
            int pol = (istr >> 7) & 1;
            int sorg = (istr >> 5) & 3;
            bool ok = false;
            if (sorg == 0)
            {
                ok = (int)(((uint32_t)(chip->ingressi() >> baseGpio) >> arg2) & 1) == pol;
            }
            else if (sorg == 1)
            {
                ok = (int)((leggiPin(s) >> arg2) & 1) == pol;
            }
            else if (sorg == 3 && chip->modello == 2350)
            {
                int pin = (int)(((m.execctrl >> 24) + (uint32_t)(arg2 & 3)) & 31);
                ok = (int)(((uint32_t)(chip->ingressi() >> baseGpio) >> pin) & 1) == pol;
            }
            else if (sorg == 2)
            {
                int k = indiceIrq(s, arg2);
                ok = (int)((irq >> k) & 1) == pol;
                if (ok && pol)
                {
                    irq &= ~(1u << k);
                }
            }
            if (!ok)
            {
                return false;
            }
            break;
        }
        case 2:
        {
            int n = arg2 ? arg2 : 32;
            uint32_t d = 0;
            switch (arg1)
            {
                case 0:
                    d = leggiPin(s);
                    break;
                case 1:
                    d = m.x;
                    break;
                case 2:
                    d = m.y;
                    break;
                case 3:
                    d = 0;
                    break;
                case 6:
                    d = m.isr;
                    break;
                case 7:
                    d = m.osr;
                    break;
            }
            if (autopush && m.isrConta >= pushSoglia)
            {
                if ((int)m.rx.size() >= capRx(s))
                {
                    return false;
                }
                m.rx.push_back(m.isr);
                m.isr = 0;
                m.isrConta = 0;
            }
            uint32_t mask = n == 32 ? 0xffffffffu : ((1u << n) - 1);
            d &= mask;
            if (inDestra)
            {
                m.isr = n == 32 ? d : ((m.isr >> n) | (d << (32 - n)));
            }
            else
            {
                m.isr = n == 32 ? d : ((m.isr << n) | d);
            }
            m.isrConta += n;
            if (m.isrConta > 32)
            {
                m.isrConta = 32;
            }
            if (autopush && m.isrConta >= pushSoglia)
            {
                if ((int)m.rx.size() < capRx(s))
                {
                    m.rx.push_back(m.isr);
                    m.isr = 0;
                    m.isrConta = 0;
                }
            }
            break;
        }
        case 3:
        {
            int n = arg2 ? arg2 : 32;
            if (autopull && m.osrConta >= pullSoglia)
            {
                if (m.tx.empty())
                {
                    return false;
                }
                m.osr = m.tx.front();
                m.tx.pop_front();
                m.osrConta = 0;
            }
            uint32_t d;
            if (outDestra)
            {
                d = n == 32 ? m.osr : (m.osr & ((1u << n) - 1));
                m.osr = n == 32 ? 0 : (m.osr >> n);
            }
            else
            {
                d = n == 32 ? m.osr : (m.osr >> (32 - n));
                m.osr = n == 32 ? 0 : (m.osr << n);
            }
            m.osrConta += n;
            if (m.osrConta > 32)
            {
                m.osrConta = 32;
            }
            switch (arg1)
            {
                case 0:
                    scriviPin(s, m.pinctrl & 31, (int)((m.pinctrl >> 20) & 63), d, false);
                    break;
                case 1:
                    m.x = d;
                    break;
                case 2:
                    m.y = d;
                    break;
                case 3:
                    break;
                case 4:
                    scriviPin(s, m.pinctrl & 31, (int)((m.pinctrl >> 20) & 63), d, true);
                    break;
                case 5:
                    m.pc = d & 31;
                    salto = true;
                    break;
                case 6:
                    m.isr = d;
                    m.isrConta = n;
                    break;
                case 7:
                    m.forzato = true;
                    m.istrForzata = (uint16_t)d;
                    break;
            }
            if (autopull && m.osrConta >= pullSoglia && !m.tx.empty())
            {
                m.osr = m.tx.front();
                m.tx.pop_front();
                m.osrConta = 0;
            }
            break;
        }
        case 4:
        {
            bool pull = (istr >> 7) & 1;
            bool se = (istr >> 6) & 1;
            bool blocca = (istr >> 5) & 1;
            if (!pull)
            {
                if (se && m.isrConta < pushSoglia)
                {
                    break;
                }
                if ((int)m.rx.size() >= capRx(s))
                {
                    if (blocca)
                    {
                        return false;
                    }
                    fdebug |= 1u << s;
                }
                else
                {
                    m.rx.push_back(m.isr);
                }
                m.isr = 0;
                m.isrConta = 0;
            }
            else
            {
                if (se && m.osrConta < pullSoglia)
                {
                    break;
                }
                if (m.tx.empty())
                {
                    if (blocca)
                    {
                        fdebug |= 1u << (24 + s);
                        return false;
                    }
                    m.osr = m.x;
                }
                else
                {
                    m.osr = m.tx.front();
                    m.tx.pop_front();
                }
                m.osrConta = 0;
            }
            break;
        }
        case 5:
        {
            int opv = (istr >> 3) & 3;
            int src = istr & 7;
            uint32_t d = 0;
            switch (src)
            {
                case 0:
                    d = leggiPin(s);
                    break;
                case 1:
                    d = m.x;
                    break;
                case 2:
                    d = m.y;
                    break;
                case 3:
                    d = 0;
                    break;
                case 5:
                {
                    int n = (int)(m.execctrl & 0xf);
                    bool rxSel = (m.execctrl >> 4) & 1;
                    int liv = rxSel ? (int)m.rx.size() : (int)m.tx.size();
                    d = liv < n ? 0xffffffffu : 0;
                    break;
                }
                case 6:
                    d = m.isr;
                    break;
                case 7:
                    d = m.osr;
                    break;
            }
            if (opv == 1)
            {
                d = ~d;
            }
            else if (opv == 2)
            {
                uint32_t r = 0;
                for (int i = 0; i < 32; i++)
                {
                    r |= ((d >> i) & 1) << (31 - i);
                }
                d = r;
            }
            switch (arg1)
            {
                case 0:
                    scriviPin(s, m.pinctrl & 31, (int)((m.pinctrl >> 20) & 63), d, false);
                    break;
                case 1:
                    m.x = d;
                    break;
                case 2:
                    m.y = d;
                    break;
                case 3:
                    if (chip->modello == 2350)
                    {
                        scriviPin(s, m.pinctrl & 31, (int)((m.pinctrl >> 20) & 63), d, true);
                    }
                    break;
                case 4:
                    m.forzato = true;
                    m.istrForzata = (uint16_t)d;
                    break;
                case 5:
                    m.pc = d & 31;
                    salto = true;
                    break;
                case 6:
                    m.isr = d;
                    m.isrConta = 0;
                    break;
                case 7:
                    m.osr = d;
                    m.osrConta = 0;
                    break;
            }
            break;
        }
        case 6:
        {
            bool cancella = (istr >> 6) & 1;
            bool aspetta = (istr >> 5) & 1;
            int k = indiceIrq(s, arg2);
            if (m.stallo && aspetta)
            {
                if ((irq >> k) & 1)
                {
                    return false;
                }
                break;
            }
            if (cancella)
            {
                irq &= ~(1u << k);
            }
            else
            {
                irq |= 1u << k;
                if (aspetta)
                {
                    m.stallo = true;
                    return false;
                }
            }
            break;
        }
        case 7:
        {
            switch (arg1)
            {
                case 0:
                    scriviPin(s, (m.pinctrl >> 5) & 31, (int)((m.pinctrl >> 26) & 7), (uint32_t)arg2, false);
                    break;
                case 1:
                    m.x = (uint32_t)arg2;
                    break;
                case 2:
                    m.y = (uint32_t)arg2;
                    break;
                case 4:
                    scriviPin(s, (m.pinctrl >> 5) & 31, (int)((m.pinctrl >> 26) & 7), (uint32_t)arg2, true);
                    break;
            }
            break;
        }
    }
    if (!salto && avanza)
    {
        m.pc = prossimo;
    }
    return true;
}

void Pio::passo(int s)
{
    Sm &m = sm[s];
    if (m.ritardo > 0)
    {
        m.ritardo--;
        return;
    }
    bool daForzata = m.forzato;
    uint16_t istr = daForzata ? m.istrForzata : memoria[m.pc & 31];
    if (!m.sidesetFatto)
    {
        applicaSideset(s, istr);
        m.sidesetFatto = true;
    }
    if (daForzata)
    {
        m.forzato = false;
    }
    bool ok = eseguiIstr(s, istr, !daForzata);
    if (!ok)
    {
        if (daForzata)
        {
            m.forzato = true;
            m.istrForzata = istr;
        }
        m.stallo = true;
        return;
    }
    m.stallo = false;
    m.sidesetFatto = false;
    int nSide = (int)((m.pinctrl >> 29) & 7);
    int bitRitardo = 5 - nSide;
    m.ritardo = ((istr >> 8) & 0x1f) & ((1 << bitRitardo) - 1);
}

void Pio::esegui(int cicli, int64_t t0, double nsCiclo)
{
    if (!(ctrl & 0xf))
    {
        return;
    }
    double div[4];
    for (int s = 0; s < 4; s++)
    {
        uint32_t di = sm[s].clkdiv >> 16;
        div[s] = (di == 0 ? 65536.0 : (double)di) + (double)((sm[s].clkdiv >> 8) & 0xff) / 256.0;
    }
    double limite = (double)cicli;
    for (int giri = 0; giri < 4000000; giri++)
    {
        int s = -1;
        double minimo = limite;
        for (int k = 0; k < 4; k++)
        {
            if (((ctrl >> k) & 1) && sm[k].fase < minimo)
            {
                minimo = sm[k].fase;
                s = k;
            }
        }
        if (s < 0)
        {
            break;
        }
        Sm &m = sm[s];
        if (m.ritardo > 0)
        {
            m.fase += div[s] * m.ritardo;
            m.ritardo = 0;
            continue;
        }
        if (!m.forzato && !m.stallo)
        {
            uint16_t istr = memoria[m.pc & 31];
            int nSide = (int)((m.pinctrl >> 29) & 7);
            int bitRitardo = 5 - nSide;
            int rit = ((istr >> 8) & 0x1f) & ((1 << bitRitardo) - 1);
            if ((istr & 0xe000) == 0 && (istr & 0x1f) == (m.pc & 31) && rit == 0)
            {
                int cond = (istr >> 5) & 7;
                uint32_t *reg = cond == 2 ? &m.x : (cond == 4 ? &m.y : nullptr);
                if (reg && *reg > 1)
                {
                    double disponibili = (limite - m.fase) / div[s];
                    uint32_t n = disponibili < 1 ? 1u : (uint32_t)disponibili;
                    if (n > *reg - 1)
                    {
                        n = *reg - 1;
                    }
                    if (!m.sidesetFatto)
                    {
                        applicaSideset(s, istr);
                        uint32_t mask = (uscite ^ ultimeUscite) | (direzioni ^ ultimeDirezioni);
                        if (mask)
                        {
                            ultimeUscite = uscite;
                            ultimeDirezioni = direzioni;
                            chip->pioCambiato(numero, mask, t0 + (int64_t)(m.fase * nsCiclo));
                        }
                    }
                    *reg -= n;
                    m.fase += div[s] * n;
                    continue;
                }
            }
        }
        passo(s);
        uint32_t mask = (uscite ^ ultimeUscite) | (direzioni ^ ultimeDirezioni);
        if (mask)
        {
            ultimeUscite = uscite;
            ultimeDirezioni = direzioni;
            chip->pioCambiato(numero, mask, t0 + (int64_t)(m.fase * nsCiclo));
        }
        if (m.stallo)
        {
            uint16_t istr = m.forzato ? m.istrForzata : memoria[m.pc & 31];
            int op = istr >> 13;
            bool attesaFifo = op == 4 || op == 2 || op == 3;
            if (op == 1 && ((istr >> 5) & 3) < 2)
            {
                if (m.versione == chip->versioneIngressi)
                {
                    attesaFifo = true;
                }
                m.versione = chip->versioneIngressi;
            }
            if (attesaFifo)
            {
                double resto = limite - m.fase;
                if (resto > div[s])
                {
                    m.fase += div[s] * (double)(int64_t)(resto / div[s]);
                }
            }
        }
        m.fase += div[s];
    }
    for (int k = 0; k < 4; k++)
    {
        if ((ctrl >> k) & 1)
        {
            sm[k].fase -= limite;
            if (sm[k].fase < 0)
            {
                sm[k].fase = 0;
            }
        }
    }
    aggiornaIrq();
}
