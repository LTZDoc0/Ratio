#include <cstdio>
#include "rs_rp.h"
#include "rp2040.h"
#include "rp_bootrom.h"

#include <cstring>
#include <string>

class EsternoRs : public Esterno
{
public:
    explicit EsternoRs(rs_t *r) : rs(r)
    {
    }
    void pin(int p, int64_t t, int oe, int livello, int pull, int perif) override
    {
        rs_rp_pin(rs, p, t, oe, livello, pull, perif);
    }
    void onda(int p, int64_t t, int livello) override
    {
        rs_rp_onda(rs, p, t, livello);
    }
    void nota(int p, int64_t t0, int64_t t1, const char *testo) override
    {
        rs_rp_nota(rs, p, t0, t1, testo);
    }
    int i2cStart(int bus, int ind7, int lettura) override
    {
        return rs_rp_i2c_start(rs, bus, ind7, lettura);
    }
    int i2cScrivi(int bus, uint8_t v) override
    {
        return rs_rp_i2c_scrivi(rs, bus, v);
    }
    int i2cLeggi(int bus, int ack) override
    {
        return rs_rp_i2c_leggi(rs, bus, ack);
    }
    void i2cStop(int bus) override
    {
        rs_rp_i2c_stop(rs, bus);
    }
    int spiByte(int bus, uint8_t v) override
    {
        return rs_rp_spi(rs, bus, v);
    }
    int adcMv(int canale) override
    {
        return rs_rp_adc(rs, canale);
    }
    void guidaEsterna(int p, int64_t t, int livello) override
    {
        rs_rp_bb(rs, p, t, livello);
    }
    int64_t prossimoEsterno() override
    {
        return rs_timer_prossimo(rs);
    }
    void scadenzeEsterne(int64_t t) override
    {
        rs_timer_scadenze(rs, t);
    }

private:
    rs_t *rs;
};

struct RpIstanza
{
    Rp2040 *chip;
    EsternoRs *est;
    int modello;
    int nGpio;
    int64_t fine;
    std::string errore;
};

static RpIstanza *ist(void *h)
{
    return static_cast<RpIstanza *>(h);
}

extern "C" void *rp_crea(rs_t *rs, int modello)
{
    RpIstanza *r = new RpIstanza();
    r->modello = modello;
    r->fine = 0;
    if (modello == 1)
    {
        r->chip = nullptr;
        r->est = nullptr;
        r->nGpio = 30;
        return r;
    }
    r->nGpio = (modello == 2351) ? 48 : 30;
    r->modello = (modello == 2351) ? 2350 : modello;
    r->chip = new Rp2040(r->nGpio, r->modello, false);
    r->est = new EsternoRs(rs);
    if (r->modello != 2350)
    {
        r->chip->caricaBootrom(ROM_RP2040_B1, sizeof(ROM_RP2040_B1));
    }
    r->chip->esterno = r->est;
    r->chip->reset();
    return r;
}

extern "C" void rp_libera(void *h)
{
    RpIstanza *r = ist(h);
    if (!r)
    {
        return;
    }
    if (r->chip)
    {
        r->chip->esterno = nullptr;
        delete r->chip;
    }
    delete r->est;
    delete r;
}

extern "C" void rp_cattura_fine(void *h, int64_t t)
{
    ist(h)->fine = t;
}

static int macchinaElf(const char *file)
{
    FILE *f = std::fopen(file, "rb");
    if (!f)
    {
        return -1;
    }
    uint8_t t[20];
    size_t n = std::fread(t, 1, sizeof(t), f);
    std::fclose(f);
    if (n < 20 || t[0] != 0x7f || t[1] != 'E')
    {
        return -1;
    }
    return t[18] | (t[19] << 8);
}

extern "C" int rp_carica_elf(void *h, const char *file)
{
    RpIstanza *r = ist(h);
    if (!r->chip)
    {
        r->errore = "cattura";
        return 4;
    }
    std::string err;
    if (r->modello == 2350)
    {
        bool rv = macchinaElf(file) == 0xf3;
        if (rv != r->chip->riscvCore)
        {
            r->chip->esterno = nullptr;
            delete r->chip;
            r->chip = new Rp2040(r->nGpio, 2350, rv);
            r->chip->esterno = r->est;
            r->chip->reset();
        }
    }
    std::string nome = file;
    bool uf2 = nome.size() > 4 && (nome.compare(nome.size() - 4, 4, ".uf2") == 0 || nome.compare(nome.size() - 4, 4, ".UF2") == 0);
    if (!(uf2 ? r->chip->caricaUf2(file, err) : r->chip->caricaElf(file, err)))
    {
        r->errore = err;
        return 4;
    }
    r->chip->reset();
    return 0;
}

extern "C" void rp_reset(void *h)
{
    RpIstanza *r = ist(h);
    if (!r->chip)
    {
        return;
    }
    std::vector<uint8_t> fl = r->chip->flash;
    r->chip->reset();
    r->chip->flash = fl;
}

extern "C" int rp_esegui(void *h, int64_t ns, int msMax)
{
    RpIstanza *r = ist(h);
    if (!r->chip)
    {
        return 0;
    }
    if (!r->chip->errore.empty())
    {
        return 3;
    }
    r->chip->esegui(ns, msMax);
    if (!r->chip->errore.empty())
    {
        return 3;
    }
    return 0;
}

extern "C" int64_t rp_ora(void *h)
{
    if (!ist(h)->chip)
    {
        return ist(h)->fine;
    }
    return ist(h)->chip->ora();
}

extern "C" void rp_ingresso(void *h, int p, int livello)
{
    if (!ist(h)->chip)
    {
        return;
    }
    ist(h)->chip->impostaEsterno(p, livello);
}

extern "C" int rp_info(void *h, int k)
{
    Rp2040 *c = ist(h)->chip;
    if (!c)
    {
        if (k == 7)
        {
            return 1000000000;
        }
        if (k == 8)
        {
            return 3300;
        }
        if (k == 11)
        {
            return 1;
        }
        return 0;
    }
    switch (k)
    {
        case 0:
            return (int)c->dimSram - 1;
        case 1:
            return (int)c->flash.size() - 1;
        case 2:
            return -1;
        case 3:
            return -1;
        case 4:
            return (int)c->core[0]->pc();
        case 5:
            return (int)c->core[0]->registro(c->riscvCore ? 2 : 13);
        case 6:
            return c->riscvCore ? 0 : (int)c->core[0]->registro(16);
        case 7:
            return 1000000000;
        case 8:
            return 3300;
        case 9:
            return 0xf;
        case 10:
            return (int)c->clkSys();
        case 11:
            return ist(h)->modello;
        case 12:
            return 2;
        case 13:
            return c->core[1]->fermo ? 0 : 1;
        case 14:
            return c->riscvCore ? 1 : 0;
    }
    return 0;
}

extern "C" int rp_memoria(void *h, int tipo, int ind)
{
    Rp2040 *c = ist(h)->chip;
    if (!c)
    {
        return -1;
    }
    if (ind < 0)
    {
        return -1;
    }
    if (tipo == 0)
    {
        if ((uint32_t)ind >= c->dimSram)
        {
            return -1;
        }
        return c->leggi8(0, 0x20000000u + (uint32_t)ind);
    }
    if (tipo == 2)
    {
        if ((size_t)ind >= c->flash.size())
        {
            return -1;
        }
        return c->flash[(size_t)ind];
    }
    return -1;
}

extern "C" uint32_t rp_registro(void *h, int core, int r)
{
    Rp2040 *c = ist(h)->chip;
    if (!c)
    {
        return 0;
    }
    if (core < 0 || core > 1)
    {
        return 0;
    }
    if (r == 15 && !c->riscvCore)
    {
        return c->core[core]->pc();
    }
    return c->core[core]->registro(r);
}

extern "C" int rp_uart_baud(void *h, int n)
{
    Rp2040 *c = ist(h)->chip;
    if (!c)
    {
        return 0;
    }
    if (n == 0)
    {
        return c->usb->connessa() ? 115200 : 0;
    }
    if (n < 1 || n > 2)
    {
        return 0;
    }
    Uart *u = c->uart[n - 1];
    uint32_t cr = u->leggi(0x30);
    if (!(cr & 1))
    {
        return 0;
    }
    double b = u->nsPerBit();
    if (b <= 0)
    {
        return 0;
    }
    return (int)(1e9 / b + 0.5);
}

extern "C" int rp_uart_leggi(void *h, int n, uint8_t *buf, int max)
{
    Rp2040 *c = ist(h)->chip;
    if (!c)
    {
        return 0;
    }
    std::deque<uint8_t> *q = nullptr;
    if (n == 0)
    {
        q = &c->usb->uscita;
    }
    else if (n == 1 || n == 2)
    {
        q = &c->uart[n - 1]->uscita;
    }
    if (!q)
    {
        return 0;
    }
    int k = 0;
    while (k < max && !q->empty())
    {
        buf[k++] = q->front();
        q->pop_front();
    }
    return k;
}

extern "C" void rp_uart_scrivi(void *h, int n, const uint8_t *buf, int len)
{
    Rp2040 *c = ist(h)->chip;
    if (!c)
    {
        return;
    }
    for (int i = 0; i < len; i++)
    {
        if (n == 0)
        {
            c->usb->ricevi(buf[i]);
        }
        else if (n == 1 || n == 2)
        {
            c->uart[n - 1]->ricevi(buf[i]);
        }
    }
}

extern "C" const char *rp_errore(void *h)
{
    RpIstanza *r = ist(h);
    if (r->chip && !r->chip->errore.empty())
    {
        return r->chip->errore.c_str();
    }
    return r->errore.c_str();
}

extern "C" int rp_flash(void *h, uint8_t *buf, int max, int scrivi)
{
    Rp2040 *c = ist(h)->chip;
    if (!c)
    {
        return 0;
    }
    int n = (int)c->flash.size();
    if (!buf)
    {
        return n;
    }
    if (max < n)
    {
        n = max;
    }
    if (scrivi)
    {
        std::memcpy(c->flash.data(), buf, (size_t)n);
    }
    else
    {
        std::memcpy(buf, c->flash.data(), (size_t)n);
    }
    return n;
}
