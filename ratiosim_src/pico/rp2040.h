#pragma once

#include "rp_usb.h"
#include "rp_perif.h"
#include "rp_base.h"

#include <deque>
#include <functional>
#include <map>

class Rp2040;

enum IrqRp2040
{
    IRQ_TIMER0 = 0,
    IRQ_PWM = 4,
    IRQ_USB = 5,
    IRQ_XIP = 6,
    IRQ_PIO0_0 = 7,
    IRQ_PIO0_1 = 8,
    IRQ_PIO1_0 = 9,
    IRQ_PIO1_1 = 10,
    IRQ_DMA0 = 11,
    IRQ_DMA1 = 12,
    IRQ_IO_BANK0 = 13,
    IRQ_IO_QSPI = 14,
    IRQ_SIO_PROC0 = 15,
    IRQ_SIO_PROC1 = 16,
    IRQ_CLOCKS = 17,
    IRQ_SPI0 = 18,
    IRQ_SPI1 = 19,
    IRQ_UART0 = 20,
    IRQ_UART1 = 21,
    IRQ_ADC = 22,
    IRQ_I2C0 = 23,
    IRQ_I2C1 = 24,
    IRQ_RTC = 25,
    IRQ_PIO2_0 = 40,
    IRQ_PIO2_1 = 41,
    IRQ_SIO_BELL = 42,
    IRQ_SIO_MTIME = 43,
    IRQ_DMA2 = 44,
    IRQ_DMA3 = 45
};

class Uart
{
public:
    Uart(Rp2040 *c, int n);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v);
    void aggiorna(int64_t ns);
    int64_t prossimo() const;
    void ricevi(uint8_t b);
    double nsPerBit() const;
    bool txLinea() const
    {
        return lineaTx;
    }
    bool dreqTx() const
    {
        return (dmacr & 2) && fifoTx.size() < ((lcrH & 0x10) ? 32u : 1u);
    }
    bool dreqRx() const
    {
        return (dmacr & 1) && !fifoRx.empty();
    }

    int numero;
    std::deque<uint8_t> uscita;

private:
    Rp2040 *chip;
    std::deque<uint8_t> fifoTx;
    std::deque<uint16_t> fifoRx;
    std::deque<uint8_t> ingresso;
    uint32_t ibrd = 0;
    uint32_t fbrd = 0;
    uint32_t lcrH = 0;
    uint32_t cr = 0x300;
    uint32_t ifls = 0x12;
    uint32_t imsc = 0;
    uint32_t ris = 0;
    uint32_t dmacr = 0;
    uint32_t lcrRegistrato = 0;
    bool trasmette = false;
    int64_t fineTx = 0;
    int64_t prossimoRx = 0;
    int64_t timeoutRx = INT64_MAX;
    uint8_t byteTx = 0;
    int64_t inizioTx = 0;
    bool lineaTx = true;
    void aggiornaIrq();
    int livelloFifo(int campo) const;
};

class FlashSpi
{
public:
    void selezione(bool attiva);
    uint8_t trasferisci(uint8_t b);
    std::vector<uint8_t> *dati = nullptr;
    bool modificata = false;

private:
    bool attiva = false;
    int fase = 0;
    uint8_t comando = 0;
    uint32_t indirizzo = 0;
    bool abilitaScrittura = false;
    uint8_t stato = 0;
};

class Rp2040 : public Bus
{
public:
    explicit Rp2040(int nGpio, int modello = 2040, bool riscv = false);
    ~Rp2040() override;

    bool caricaElf(const std::string &percorso, std::string &errore);
    bool caricaUf2(const std::string &percorso, std::string &errore);
    void caricaBootrom(const uint8_t *d, size_t n);
    void reset();
    void esegui(int64_t durataNs, int msMax);
    int64_t ora() const
    {
        return tCorrente;
    }

    uint32_t leggi32(int core, uint32_t a) override;
    uint16_t leggi16(int core, uint32_t a) override;
    uint8_t leggi8(int core, uint32_t a) override;
    void scrivi32(int core, uint32_t a, uint32_t v) override;
    void scrivi16(int core, uint32_t a, uint16_t v) override;
    void scrivi8(int core, uint32_t a, uint8_t v) override;
    void segnalaEvento(int core) override;
    int attesaAccesso(uint32_t a) override;
    bool chiamataRom(int core, uint32_t pc) override;

    void impostaIrq(int n, bool livello);
    double clkSys() const
    {
        return frequenzaSys;
    }
    double clkPeri() const
    {
        return frequenzaPeri;
    }
    void pinCambiato();
    void aggiornaPin(int64_t t, uint64_t maschera = ~0ull);
    void pioCambiato(int n, uint32_t maschera, int64_t t);
    bool dreqAttivo(int n, bool consuma);
    uint64_t livelliPin() const;
    uint64_t ingressi() const
    {
        return livelloPrec;
    }
    uint32_t versioneIngressi = 0;
    void impostaEsterno(int p, int livello);
    int livelloIngresso(int p) const;
    void onda(int p, int64_t t, int livello);
    void nota(int p, int64_t t0, int64_t t1, const char *testo);
    Esterno *est()
    {
        return esterno ? esterno : &esternoNullo;
    }
    bool pwmUsato(int s) const;
    bool dmaUsaPwm(int s) const;
    int funzionePin(int p) const;
    void uartByte(int n, bool tx, int64_t t, uint8_t v, double nsBit, int bit, int stop);

    Processore *core[2];
    std::vector<uint8_t> flash;
    Uart *uart[2];
    UsbCdc *usb;
    I2c *i2c[2];
    Spi *spi[2];
    Pwm *pwm;
    Adc *adc;
    Dma *dma;
    Pio *pio[3];
    int modello = 2040;
    bool riscvCore = false;
    uint32_t dimSram = 264 * 1024;
    uint32_t dimRom = 16384;
    Esterno *esterno = nullptr;
    uint8_t pinOe[48];
    uint8_t pinLiv[48];
    uint8_t pinPull[48];
    uint8_t pinPerif[48];
    uint8_t pinEst[48];
    uint8_t pinBb[48];
    I2cBitBang *bitBang[2];
    std::string errore;
    int riavvii = 0;
    int nGpio;
    uint64_t gpioOut = 0;
    uint64_t gpioOe = 0;

private:
    void toccaRiserva(int c, uint32_t a)
    {
        Processore *o = core[c ^ 1];
        if (o->riservaAttiva && ((o->riservaIndirizzo ^ a) & ~7u) == 0)
        {
            o->riservaAttiva = false;
        }
    }
    std::vector<uint8_t> bootrom;
    std::vector<uint8_t> sram;
    std::vector<uint8_t> cacheXip;
    std::vector<uint8_t> dpram;
    int64_t tNs = 0;
    double restoNs = 0;
    double frequenzaSys = 6.5e6;
    double frequenzaPeri = 0;
    double frequenzaRef = 6.5e6;
    double frequenzaUsb = 0;
    double frequenzaAdc = 0;

    uint32_t regResets = 0x01ffffff;
    uint32_t psmFrceOn = 0;
    uint32_t psmFrceOff = 0;
    uint32_t clkCtrl[10];
    uint32_t clkDiv[10];
    uint32_t pllCs[2];
    uint32_t pllPwr[2];
    uint32_t pllFb[2];
    uint32_t pllPrim[2];
    uint32_t xoscCtrl = 0;
    uint32_t fc0Src = 0;
    uint32_t wdCtrl = 0;
    uint32_t wdLoad = 0;
    uint32_t wdReason = 0;
    uint32_t wdScratch[8];
    uint32_t rtcCtrl = 0;
    uint32_t rtcSetup0 = 0;
    uint32_t rtcSetup1 = 0;
    int64_t rtcSecondi = 0;
    int64_t rtcRif = 0;
    uint32_t leggiRtc(uint32_t off);
    void scriviRtc(uint32_t off, uint32_t v);
    uint32_t wdTick = 0;
    std::map<uint32_t, uint32_t> registri;

    uint32_t ioCtrl[48];
    uint32_t ioIntr[6];
    uint32_t ioInte[2][6];
    uint32_t ioIntf[2][6];
    uint32_t qspiCtrl[6];
    uint32_t padCtrl[48];
    uint64_t livelloPrec = 0;

    std::deque<uint32_t> fifo[2];
    bool fifoWof[2];
    bool fifoRoe[2];
    uint32_t spinlock = 0;
    int32_t divDividendo[2];
    int32_t divDivisore[2];
    uint32_t divQuoziente[2];
    uint32_t divResto[2];
    uint32_t divCsr[2];

    uint64_t tempoUsBase = 0;
    uint32_t timerHrLatch = 0;
    uint32_t allarme[4];
    uint32_t armati = 0;
    uint32_t timerIntr = 0;
    uint32_t timerInte = 0;
    uint32_t timerIntf = 0;

    uint32_t ssiCtrl0 = 0;
    uint32_t ssiCtrl1 = 0;
    uint32_t ssiEn = 0;
    uint32_t ssiSer = 0;
    uint32_t ssiBaud = 0;
    uint32_t ssiSpiCtrl = 0;
    std::deque<uint32_t> ssiRx;
    FlashSpi memFlash;
    bool flashSelezionata = false;

    uint64_t irqLinee = 0;

    uint32_t leggiPeriferica(int core, uint32_t a);
    void scriviPeriferica(int core, uint32_t a, uint32_t v);
    uint32_t leggiSio(int core, uint32_t off);
    void scriviSio(int core, uint32_t off, uint32_t v);
    uint32_t leggiClocks(uint32_t off);
    void scriviClocks(uint32_t off, uint32_t v);
    uint32_t leggiIo(uint32_t off);
    void scriviIo(uint32_t off, uint32_t v);
    uint32_t leggiTimer(uint32_t off);
    void scriviTimer(uint32_t off, uint32_t v);
    uint32_t leggiSsi(uint32_t off);
    void scriviSsi(uint32_t off, uint32_t v);
    void aggiornaFlashCs();
    void ricalcolaClock();
    double frequenzaPll(int n) const;
    double sorgenteAux(int gen, int aux) const;
    uint64_t tempoUs() const;
    void aggiornaTimer();
    void aggiornaSio();
    void aggiornaIoIrq();
    int64_t prossimoEvento() const;
    void aggiornaPeriferiche();
    Esterno esternoNullo;
    std::vector<uint8_t> bootram;
    bool core1InRom = false;
    int lancioPasso = 0;
    uint32_t lancioDati[6];
    uint32_t mtimeCtrl = 0;
    uint64_t mtimeBase = 0;
    int64_t mtimeRif = 0;
    uint64_t mtimecmp[2];
    uint32_t softIrq = 0;
    uint32_t campanelli[2];
    uint32_t bootlock = 0;
    uint32_t qmiCsr = 0;
    std::deque<uint32_t> qmiRx;
    bool qmiAutoCs = false;
    uint32_t leggiTimer2350(int n, uint32_t off);
    void scriviTimer2350(int n, uint32_t off, uint32_t v);
    uint32_t leggiIo2350(uint32_t off);
    void scriviIo2350(uint32_t off, uint32_t v);
    void azzeraPerReset(uint32_t bit);
    void irqLocaleSio(int c);
    uint32_t argomento(int c, int i);
    void risultato(int c, uint32_t v);
    uint32_t eseguiRom(int c, uint16_t codice);
    int sorgenteFifoLancio = 0;
    uint32_t leggi32_2350(int core, uint32_t a);
    void scrivi32_2350(int core, uint32_t a, uint32_t v);
    uint32_t leggiPeriferica2350(int core, uint32_t a);
    void scriviPeriferica2350(int core, uint32_t a, uint32_t v);
    uint32_t leggiSio2350(int core, uint32_t off);
    void scriviSio2350(int core, uint32_t off, uint32_t v);
    uint64_t mtimeAdesso() const;
    void aggiornaMtime();
    void avvioHle();
    void costruisciRom2350();
    bool fifoLancio(uint32_t v);
    int irqModello(int n) const;
    uint32_t bitReset(int periferica) const;
    bool inBitBang = false;
    int64_t tempoAzzerato = 0;
    int riavvioRichiesto = 0;
    int64_t wdRif = 0;
    uint32_t wdContatore() const;
    void riavvia(int causa);
    int64_t tCorrente = 0;
    void calcolaPin(int p, int &oe, int &liv, int &pull, int &perif) const;
};
