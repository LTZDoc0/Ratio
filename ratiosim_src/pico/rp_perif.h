#pragma once

#include <cstdint>
#include <deque>
#include <string>

class Rp2040;

class Esterno
{
public:
    virtual ~Esterno()
    {
    }
    virtual void pin(int p, int64_t t, int oe, int livello, int pull, int perif)
    {
    }
    virtual void onda(int p, int64_t t, int livello)
    {
    }
    virtual void nota(int p, int64_t t0, int64_t t1, const char *testo)
    {
    }
    virtual int i2cStart(int bus, int ind7, int lettura)
    {
        return 0;
    }
    virtual int i2cScrivi(int bus, uint8_t v)
    {
        return 0;
    }
    virtual int i2cLeggi(int bus, int ack)
    {
        return 0xff;
    }
    virtual void i2cStop(int bus)
    {
    }
    virtual int spiByte(int bus, uint8_t v)
    {
        return -1;
    }
    virtual int adcMv(int canale)
    {
        return 0;
    }
    virtual void guidaEsterna(int p, int64_t t, int livello)
    {
    }
    virtual int64_t prossimoEsterno()
    {
        return INT64_MAX;
    }
    virtual void scadenzeEsterne(int64_t t)
    {
    }
};

class I2c
{
public:
    I2c(Rp2040 *c, int n);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v);
    void aggiorna(int64_t ns);
    int64_t prossimo() const;
    bool attivo() const
    {
        return (abilita & 1) != 0;
    }
    bool dreqTx() const;
    bool dreqRx() const;
    int numero;

private:
    Rp2040 *chip;
    uint32_t con = 0x65;
    uint32_t tar = 0x55;
    uint32_t sar = 0x55;
    uint32_t ssHcnt = 0x28;
    uint32_t ssLcnt = 0x2f;
    uint32_t fsHcnt = 0x06;
    uint32_t fsLcnt = 0x0d;
    uint32_t intrMask = 0x8ff;
    uint32_t raw = 0;
    uint32_t rxTl = 0;
    uint32_t txTl = 0;
    uint32_t abilita = 0;
    uint32_t sdaHold = 1;
    uint32_t abrtSorgente = 0;
    uint32_t dmaCr = 0;
    uint32_t dmaTdlr = 0;
    uint32_t dmaRdlr = 0;
    uint32_t sdaSetup = 0x64;
    uint32_t spkLen = 7;
    std::deque<uint16_t> fifoTx;
    std::deque<uint8_t> fifoRx;
    bool occupato = false;
    bool lettura = false;
    bool indirizzato = false;
    int64_t tLibero = 0;
    int64_t tProssimo = INT64_MAX;
    int64_t cursore = 0;
    double periodoNs() const;
    void aggiornaIrq();
    void pianifica();
    void eseguiComando();
    void ondaBit(int64_t &t, double T, int b);
    void ondaByte(uint8_t v, int ack, const char *testo);
    void ondaStart(bool ripeti);
    void ondaStop();
    int pinSda() const;
    int pinScl() const;
};

class Spi
{
public:
    Spi(Rp2040 *c, int n);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v);
    void aggiorna(int64_t ns);
    int64_t prossimo() const;
    bool attivo() const
    {
        return (cr1 & 2) != 0;
    }
    int cpol() const
    {
        return (cr0 >> 6) & 1;
    }
    bool dreqTx() const;
    bool dreqRx() const;
    int numero;

private:
    Rp2040 *chip;
    uint32_t cr0 = 0;
    uint32_t cr1 = 0;
    uint32_t cpsr = 0;
    uint32_t imsc = 0;
    uint32_t ris = 0;
    uint32_t dmacr = 0;
    std::deque<uint16_t> fifoTx;
    std::deque<uint16_t> fifoRx;
    bool occupato = false;
    uint16_t inCorso = 0;
    int64_t tFine = INT64_MAX;
    int64_t tLibero = 0;
    double nsBit() const;
    void aggiornaIrq();
    void avvia(int64_t t);
    void ondaFrame(int64_t t0, uint16_t mosi, uint16_t miso, int bit);
    int pinRuolo(int ruolo) const;
};

class Pwm
{
public:
    explicit Pwm(Rp2040 *c);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v);
    void aggiorna(int64_t ns);
    int64_t prossimo() const;
    int livello(int slice, int canale) const
    {
        return uscita[slice][canale];
    }
    bool dreq(int slice);
    bool dreqPronto(int slice) const
    {
        return dreqPendente[slice] > 0;
    }
    void sincronizza();

private:
    Rp2040 *chip;
    uint32_t csr[12];
    uint32_t div[12];
    uint32_t cc[12];
    uint32_t top[12];
    uint32_t intr = 0;
    uint32_t inte = 0;
    uint32_t intf = 0;
    int64_t t0[12];
    uint32_t ctrBase[12];
    int64_t prossimoBordo[12];
    int uscita[12][2];
    int dreqPendente[12];
    int nSlice = 8;
    uint32_t gb = 0xa0;
    double nsTick(int s) const;
    uint32_t contatore(int s, int64_t t) const;
    int64_t periodoTick(int s) const;
    void ribasa(int s, int64_t t);
    void calcolaProssimo(int s, int64_t t);
    void livelliA(int s, uint32_t ctr, bool discesa, int &a, int &b) const;
    void aggiornaIrq();
};

class Adc
{
public:
    explicit Adc(Rp2040 *c);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v);
    void aggiorna(int64_t ns);
    int64_t prossimo() const;
    bool dreq() const;
    int mvCanale[9];
    int nCanali = 5;

private:
    Rp2040 *chip;
    uint32_t cs = 0;
    uint32_t risultato = 0;
    uint32_t fcs = 0;
    uint32_t divisore = 0;
    uint32_t inte = 0;
    uint32_t intf = 0;
    std::deque<uint16_t> fifo;
    bool errFifo = false;
    int64_t tFine = INT64_MAX;
    bool sovraccarico = false;
    bool sottoflusso = false;
    void avvia(int64_t t);
    void aggiornaIrq();
    uint32_t intr() const;
};

class I2cBitBang
{
public:
    I2cBitBang(Rp2040 *c, int bus);
    void reset();
    void controlla(int64_t t);
    int sda = -1;
    int scl = -1;
    int bus;

private:
    enum Stato
    {
        BB_LIBERO,
        BB_BYTE,
        BB_ACK_SLAVE,
        BB_DATI_R,
        BB_ACK_MASTER,
        BB_ATTESA
    };
    Rp2040 *chip;
    Stato stato = BB_LIBERO;
    int prevSda = 1;
    int prevScl = 1;
    int nbit = 0;
    uint8_t byte = 0;
    bool indirizzo = false;
    bool lettura = false;
    bool attivo = false;
    bool ack = false;
    bool masterAck = false;
    int64_t tByte = 0;
    void guida(int64_t t, int livello);
};

class Dma
{
public:
    explicit Dma(Rp2040 *c);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v, uint32_t grezzo);
    int esegui(int cicli);
    bool pronto() const;
    bool usaPwm(int s) const;

private:
    struct Canale
    {
        uint32_t lettura = 0;
        uint32_t scrittura = 0;
        uint32_t conteggio = 0;
        uint32_t rimasti = 0;
        uint32_t ctrl = 0;
        uint32_t modo = 0;
        bool occupato = false;
    };
    Rp2040 *chip;
    Canale ch[16];
    int nCanali = 12;
    bool nuovo = false;
    uint32_t intr = 0;
    uint32_t inte[4];
    uint32_t intf[4];
    uint32_t timer[4];
    uint64_t accTimer[4];
    uint32_t creditiTimer[4];
    uint32_t sniffCtrl = 0;
    uint32_t sniffDati = 0;
    int prossimoCanale = 0;
    void avvia(int c);
    void completa(int c);
    void aggiornaIrq();
    bool dreq(int treq, bool consuma);
    void sniff(uint32_t v, int dim);
    uint32_t leggiCanale(int c, uint32_t r);
    void scriviCanale(int c, uint32_t r, uint32_t v);
    uint32_t leggi2350(uint32_t off);
    void scrivi2350(uint32_t off, uint32_t v, uint32_t grezzo);
};

class Pio
{
public:
    Pio(Rp2040 *c, int n);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v, uint32_t grezzo);
    void esegui(int cicli, int64_t t0, double nsCiclo);
    bool attivo() const
    {
        return (ctrl & 0xf) != 0;
    }
    bool dreqTx(int sm) const;
    bool dreqRx(int sm) const;
    void dmaScrittoTx(int sm, uint32_t v);
    uint32_t dmaLettoRx(int sm);
    uint32_t uscite = 0;
    uint32_t direzioni = 0;
    uint32_t baseGpio = 0;
    uint32_t ultimeUscite = 0;
    uint32_t ultimeDirezioni = 0;
    int numero;

private:
    struct Sm
    {
        uint32_t clkdiv = 0x10000;
        uint32_t execctrl = 0x1f000;
        uint32_t shiftctrl = 0xc0000;
        uint32_t pinctrl = 0x14000000;
        uint32_t pc = 0;
        uint32_t x = 0;
        uint32_t y = 0;
        uint32_t isr = 0;
        uint32_t osr = 0;
        int isrConta = 0;
        int osrConta = 32;
        int ritardo = 0;
        bool stallo = false;
        bool forzato = false;
        uint16_t istrForzata = 0;
        bool sidesetFatto = false;
        double fase = 0;
        uint32_t versione = 0;
        std::deque<uint32_t> tx;
        std::deque<uint32_t> rx;
    };
    Rp2040 *chip;
    Sm sm[4];
    uint16_t memoria[32];
    uint32_t ctrl = 0;
    uint32_t irq = 0;
    uint32_t fdebug = 0;
    uint32_t inSyncBypass = 0;
    uint32_t inte[2];
    uint32_t intf[2];
    void passo(int s);
    bool eseguiIstr(int s, uint16_t istr, bool avanza);
    void applicaSideset(int s, uint16_t istr);
    void scriviPin(int s, uint32_t base, int conta, uint32_t valore, bool dir);
    uint32_t leggiPin(int s);
    int capTx(int s) const;
    int capRx(int s) const;
    uint32_t intr() const;
    void aggiornaIrq();
    void riavvia(int s);
    int indiceIrq(int s, int idx) const;
    uint32_t statoFifo(int s) const;
};
