using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Utilitarios;

/// <summary>
/// Testa os segmentos TXT novos diretamente no conversor da DLL.
/// </summary>
[Trait("DFe", "NFe")]
public class NFeTxtNovoSchemaTest
{
    private static string[] MassaBase() => File.ReadAllLines(Path.Combine(
        Environment.CurrentDirectory, @"NFe\Resources\Txt", "000000001-rtc-zerado-nfe.txt"));

    private static string[] AdicionarApos(string[] linhas, string prefixo, params string[] segmentos)
    {
        var resultado = new List<string>();
        foreach (var linha in linhas)
        {
            resultado.Add(linha);
            if (linha.StartsWith(prefixo, StringComparison.Ordinal)) resultado.AddRange(segmentos);
        }
        return resultado.ToArray();
    }

    private static NFeTxtConversaoResultado Converter(string[] linhas)
    {
        var arquivo = Path.GetTempFileName();
        try
        {
            File.WriteAllLines(arquivo, linhas);
            return new NFeTxtConverter().Converter(arquivo);
        }
        finally
        {
            File.Delete(arquivo);
        }
    }

    [Theory]
    [InlineData(22)]
    [InlineData(24)]
    [InlineData(25)]
    public void N10PreservaAsPosicoesDosLayoutsAnteriores(int pipes)
    {
        var xml = GrupoIcms90(ConverterN10(SegmentoN10(pipes)));

        Assert.Equal("37.50", xml["vBC"]?.InnerText);
        Assert.Equal("10.0000", xml["pRedBC"]?.InnerText);
        Assert.Equal("6.75", xml["vICMS"]?.InnerText);
        Assert.Equal("2.25", xml["vICMSST"]?.InnerText);
        Assert.Equal("1.25", xml["vICMSDeson"]?.InnerText);
        Assert.Equal(pipes >= 24 ? "0.50" : null, xml["vICMSSTDeson"]?.InnerText);
        Assert.Equal(pipes == 25 ? "1" : null, xml["indDeduzDeson"]?.InnerText);
        Assert.DoesNotContain(xml.ChildNodes.Cast<XmlElement>(), tag => CamposNovosN10.Contains(tag.LocalName));
    }

    [Fact]
    public void N10EstendidoVazioGeraOMesmoXmlDoN10De25Pipes()
    {
        var anterior = ConverterN10(SegmentoN10(25));
        var estendido = ConverterN10(SegmentoN10(25, "", "", "", "", "", "", ""));

        Assert.True(anterior.Sucesso, anterior.MensagemErro);
        Assert.True(estendido.Sucesso, estendido.MensagemErro);
        Assert.Equal(Assert.Single(anterior.Documentos).Xml, Assert.Single(estendido.Documentos).Xml);
    }

    [Theory]
    [InlineData("0.00", true)]
    [InlineData("0.0000", true)]
    [InlineData("", true)]
    [InlineData(null, false)]
    public void N10EstendidoSerializaCamposInformadosEPreservaZero(string fcpEfetivo, bool incluirUltimaColuna)
    {
        var novos = new List<string> { "PR000001", "6.75", "12.1250", "0.00", "25.0000", "0.00" };
        if (incluirUltimaColuna)
        {
            novos.Add(fcpEfetivo);
        }

        var icms = GrupoIcms90(ConverterN10(SegmentoN10(25, novos.ToArray())));
        var filhos = icms.ChildNodes.Cast<XmlElement>().ToArray();
        var esperados = new List<string> { "PR000001", "6.75", "12.1250", "0.00", "25.0000", "0.00" };
        if (!string.IsNullOrEmpty(fcpEfetivo))
        {
            esperados.Add("0.00");
        }

        var tagsNovas = filhos.Where(tag => CamposNovosN10.Contains(tag.LocalName)).ToArray();
        Assert.Equal(CamposNovosN10.Take(esperados.Count), tagsNovas.Select(tag => tag.LocalName));
        Assert.Equal(esperados, tagsNovas.Select(tag => tag.InnerText));
        Assert.Equal("1", icms["indDeduzDeson"]?.InnerText);
    }

    [Theory]
    [InlineData("PR000001")]
    [InlineData("PR00000001")]
    public void N10EstendidoAceitaApenasOBeneficioFiscal(string codigo)
    {
        var icms = GrupoIcms90(ConverterN10(SegmentoN10(25, codigo)));

        Assert.Equal(codigo, icms["cBenefRBC"]?.InnerText);
        Assert.DoesNotContain(icms.ChildNodes.Cast<XmlElement>(), tag => CamposNovosN10.Skip(1).Contains(tag.LocalName));
    }

    [Theory]
    [InlineData("")]
    [InlineData("extra")]
    public void N10EstendidoRejeitaPipeExcedente(string colunaExcedente)
    {
        var resultado = ConverterN10(
            SegmentoN10(25, "PR000001", "6.75", "12.1250", "0.00", "25.0000", "0.00", "0.00", colunaExcedente));

        Assert.False(resultado.Sucesso);
        Assert.Empty(resultado.Documentos);
        Assert.Contains("N10: são permitidos até 32 pipes. Foram informados 33.", resultado.MensagemErro);
    }

    [Theory]
    [InlineData(1, "0.004", "vICMSOp", 2)]
    [InlineData(2, "0.00004", "pDif", 4)]
    [InlineData(3, "0.004", "vICMSDif", 2)]
    [InlineData(4, "0.00004", "pFCPDif", 4)]
    [InlineData(5, "0.004", "vFCPDif", 2)]
    [InlineData(6, "0.004", "vFCPEfet", 2)]
    public void N10EstendidoRejeitaPrecisaoExcedente(int coluna, string valor, string tag, int casas)
    {
        var novos = new[] { "PR000001", "6.75", "12.1250", "0.00", "25.0000", "0.00", "0.00" };
        novos[coluna] = valor;
        var resultado = ConverterN10(SegmentoN10(25, novos));

        Assert.False(resultado.Sucesso);
        Assert.Empty(resultado.Documentos);
        Assert.Contains($"N10: {tag} admite até {casas} casas decimais. Valor informado: '{valor}'.", resultado.MensagemErro);
    }

    [Fact]
    public void N10EstendidoRejeitaBeneficioFiscalDeNoveCaracteres()
    {
        var resultado = ConverterN10(SegmentoN10(25, "PR0000001"));

        Assert.False(resultado.Sucesso);
        Assert.Empty(resultado.Documentos);
        Assert.Contains("N10: cBenefRBC deve ter 8 ou 10 caracteres quando informado.", resultado.MensagemErro);
    }

    [Theory]
    [InlineData("0.00", "", "", "", "informe vICMSOp, pDif e vICMSDif em conjunto")]
    [InlineData("", "", "0.0000", "", "informe pFCPDif e vFCPDif em conjunto")]
    [InlineData("0.00", "12abc", "", "", "inválido para PDif")]
    public void N10EstendidoRejeitaDiferimentoIncompletoOuInvalido(
        string operacao, string percentual, string percentualFcp, string diferidoFcp, string mensagem)
    {
        var resultado = ConverterN10(SegmentoN10(25, "", operacao, percentual, "", percentualFcp, diferidoFcp, ""));

        Assert.False(resultado.Sucesso);
        Assert.Empty(resultado.Documentos);
        Assert.Contains(mensagem, resultado.MensagemErro);
    }

    private static readonly string[] CamposNovosN10 =
        { "cBenefRBC", "vICMSOp", "pDif", "vICMSDif", "pFCPDif", "vFCPDif", "vFCPEfet" };

    private static string SegmentoN10(int pipes, params string[] colunasNovas)
    {
        var colunasAnteriores = new[]
        {
            "N10", "0", "90", "3", "37.50", "10.0000", "18.0000", "6.75", "37.50", "2.0000", "0.75",
            "4", "0.0000", "0.0000", "50.00", "18.0000", "2.25", "50.00", "2.0000", "1.00",
            "1.25", "9", "0.50", "9", "1"
        };
        return string.Join("|", colunasAnteriores.Take(pipes).Concat(colunasNovas)) + "|";
    }

    private static NFeTxtConversaoResultado ConverterN10(string segmento)
    {
        var linhas = MassaBase();
        var indice = Array.FindIndex(linhas, linha => linha.StartsWith("N02|", StringComparison.Ordinal));
        Assert.True(indice >= 0);
        linhas[indice] = segmento;
        return Converter(linhas);
    }

    private static XmlElement GrupoIcms90(NFeTxtConversaoResultado resultado)
    {
        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
        return Assert.IsType<XmlElement>(xml.SelectSingleNode("//*[local-name()='ICMS']/*[local-name()='ICMS90']"));
    }

    [Fact]
    public void DeveGerarValoresLiquidosIcmsPrevistoEPagamentosVinculados()
    {
        var linhas = MassaBase();
        var indicePrimeiroIcms = Array.FindIndex(linhas, linha => linha.StartsWith("N02|", StringComparison.Ordinal));
        linhas[indicePrimeiroIcms] = "NB01|0.00|";
        linhas = AdicionarApos(linhas, "I|", "I11A|25.0000000001|37.50|");
        linhas = AdicionarApos(linhas, "W02|", "W01A|75.30|");
        linhas = AdicionarApos(linhas, "YA|",
            "YV01|1|TRANSACAO-01|01|99999999000191|99999999|",
            "YV01|990|TRANSACAO-02|03|99999999000191|99999999|");

        var resultado = Converter(linhas);
        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
        Assert.Equal(2, xml.SelectNodes("//*[local-name()='prod']/*[local-name()='vUnComLiq']").Count);
        Assert.Equal("25.0000000001", xml.SelectSingleNode("//*[local-name()='vUnComLiq']")?.InnerText);
        Assert.Equal("37.50", xml.SelectSingleNode("//*[local-name()='vProdLiq']")?.InnerText);
        Assert.Equal("0.00", xml.SelectSingleNode("//*[local-name()='ICMSPrevistoPagtoAntecip']/*[local-name()='vICMSPrevisto']")?.InnerText);
        Assert.Equal("75.30", xml.SelectSingleNode("//*[local-name()='total']/*[local-name()='vProdLiqTot']")?.InnerText);
        Assert.Equal(2, xml.SelectNodes("//*[local-name()='gPgtoVinc']/*[local-name()='gPgto']").Count);
        Assert.Equal("990", xml.SelectNodes("//*[local-name()='gPgtoVinc']/*[local-name()='gPgto']")[1].Attributes["nPag"].Value);
        Assert.Equal("TRANSACAO-02", xml.SelectNodes("//*[local-name()='gPgtoVinc']/*[local-name()='gPgto']")[1].Attributes["idTransacao"].Value);

        var filhosProduto = xml.SelectSingleNode("//*[local-name()='prod']").ChildNodes.Cast<XmlNode>().Select(no => no.LocalName).ToList();
        var indiceValorBruto = filhosProduto.IndexOf("vProd");
        Assert.Equal(new[] { "vProd", "vUnComLiq", "vProdLiq", "cEANTrib" }, filhosProduto.Skip(indiceValorBruto).Take(4));
        Assert.Equal("vProdLiqTot", xml.SelectSingleNode("//*[local-name()='total']").FirstChild.LocalName);

        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        Assert.Contains("Signature", validacao.ErrorMessage);
        Assert.Equal(1, validacao.ErrorMessage.Split(new[] { "Linha:" }, StringSplitOptions.None).Length - 1);
    }

    [Fact]
    public void DeveOmitirNovosCamposQuandoTxtNaoOsInforma()
    {
        var resultado = Converter(MassaBase());
        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = Assert.Single(resultado.Documentos).Xml;
        foreach (var tag in new[] { "vUnComLiq", "vProdLiq", "vProdLiqTot", "ICMSPrevistoPagtoAntecip", "gPgtoVinc",
            "tpRegimeIBSCBS", "cAtivSN", "gTribSN" })
        {
            Assert.DoesNotContain("<" + tag, xml);
        }
    }

    [Fact]
    public void DeveGerarTributacaoSimplesNacionalPorItemETotal()
    {
        var linhas = AdicionarApos(MassaBase(), "C|", "C21|1|");
        linhas = AdicionarApos(linhas, "I|", "I17A|01|");
        linhas = AdicionarApos(linhas, "UB12|", "UB132|1.2345|1.23|2.3456|0.00|");
        var segundoGrupo = Array.FindIndex(linhas, Array.FindIndex(linhas, linha => linha.StartsWith("UB132|", StringComparison.Ordinal)) + 1,
            linha => linha.StartsWith("UB132|", StringComparison.Ordinal));
        linhas[segundoGrupo] = "UB132|||0.00|0.00|";
        linhas = AdicionarApos(linhas, "W50|", "W59F|1.23|0.00|");

        var resultado = Converter(linhas);
        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);

        Assert.Equal("1", xml.SelectSingleNode("//*[local-name()='emit']/*[local-name()='tpRegimeIBSCBS']")?.InnerText);
        Assert.Equal(2, xml.SelectNodes("//*[local-name()='prod']/*[local-name()='cAtivSN' and text()='01']").Count);
        var grupos = xml.SelectNodes("//*[local-name()='det']/*[local-name()='imposto']/*[local-name()='IBSCBS']/*[local-name()='gTribSN']");
        Assert.Equal(2, grupos.Count);
        Assert.Equal("1.2345", grupos[0].SelectSingleNode("*[local-name()='gIBSSN']/*[local-name()='pIBSSN']")?.InnerText);
        Assert.Equal("1.23", grupos[0].SelectSingleNode("*[local-name()='gIBSSN']/*[local-name()='vIBSSN']")?.InnerText);
        Assert.Equal("2.3456", grupos[0].SelectSingleNode("*[local-name()='gCBSSN']/*[local-name()='pCBSSN']")?.InnerText);
        Assert.Equal("0.00", grupos[0].SelectSingleNode("*[local-name()='gCBSSN']/*[local-name()='vCBSSN']")?.InnerText);
        Assert.Null(grupos[1].SelectSingleNode("*[local-name()='gIBSSN']"));
        Assert.Equal("0.00", grupos[1].SelectSingleNode("*[local-name()='gCBSSN']/*[local-name()='pCBSSN']")?.InnerText);
        var total = xml.SelectSingleNode("//*[local-name()='IBSCBSTot']/*[local-name()='gTribSN']");
        Assert.Equal("1.23", total.SelectSingleNode("*[local-name()='vIBSSN']")?.InnerText);
        Assert.Equal("0.00", total.SelectSingleNode("*[local-name()='vCBSSN']")?.InnerText);

        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        Assert.Contains("Signature", validacao.ErrorMessage);
        Assert.Equal(1, validacao.ErrorMessage.Split(new[] { "Linha:" }, StringSplitOptions.None).Length - 1);
    }

    [Theory]
    [InlineData("C21|0|", "tpRegimeIBSCBS")]
    [InlineData("C21|5|", "tpRegimeIBSCBS")]
    public void DeveCriticarRegimeInvalido(string segmento, string erro)
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "C|", segmento));
        Assert.False(resultado.Sucesso);
        Assert.Contains(erro, resultado.MensagemErro);
    }

    [Theory]
    [InlineData("I17A|1|", "cAtivSN")]
    [InlineData("I17A|05|", "cAtivSN")]
    public void DeveCriticarAtividadeInvalida(string segmento, string erro)
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "I|", segmento));
        Assert.False(resultado.Sucesso);
        Assert.Contains(erro, resultado.MensagemErro);
    }

    [Theory]
    [InlineData("UB132|1.00||2.00|0.00|", "pIBSSN e vIBSSN")]
    [InlineData("UB132||1.00|2.00|0.00|", "pIBSSN e vIBSSN")]
    [InlineData("UB132|1.00|1.00||0.00|", "pCBSSN")]
    [InlineData("UB132|1.00|1.00|2.00||", "vCBSSN")]
    public void DeveCriticarGrupoSimplesNacionalIncompleto(string segmento, string erro)
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "UB12|", segmento));
        Assert.False(resultado.Sucesso);
        Assert.Contains(erro, resultado.MensagemErro);
    }

    [Fact]
    public void DevePreservarValoresLiquidosZeradosInformadosExplicitamente()
    {
        var linhas = AdicionarApos(MassaBase(), "I|", "I11A|0.0000000000|0.00|");
        linhas = AdicionarApos(linhas, "W02|", "W01A|0.00|");

        var resultado = Converter(linhas);
        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
        Assert.Equal(2, xml.SelectNodes("//*[local-name()='vUnComLiq' and text()='0']").Count);
        Assert.Equal(2, xml.SelectNodes("//*[local-name()='vProdLiq' and text()='0.00']").Count);
        Assert.Equal("0.00", xml.SelectSingleNode("//*[local-name()='vProdLiqTot']")?.InnerText);

        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        Assert.Contains("Signature", validacao.ErrorMessage);
        Assert.Equal(1, validacao.ErrorMessage.Split(new[] { "Linha:" }, StringSplitOptions.None).Length - 1);
    }

    [Fact]
    public void DevePreservarCnpjAlfanumericoDosPagamentosVinculados()
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "YA|",
            "YV01|1|TRANSACAO-ALFANUMERICA|01|ABCD1234EFGH91|ABCD1234|"));

        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
        Assert.Equal("ABCD1234EFGH91", xml.SelectSingleNode("//*[local-name()='gPgtoVinc']/*[local-name()='gPgto']/*[local-name()='CNPJReceb']")?.InnerText);
        Assert.Equal("ABCD1234", xml.SelectSingleNode("//*[local-name()='gPgtoVinc']/*[local-name()='gPgto']/*[local-name()='CNPJBasePSP']")?.InnerText);

        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        Assert.Contains("Signature", validacao.ErrorMessage);
        Assert.Equal(1, validacao.ErrorMessage.Split(new[] { "Linha:" }, StringSplitOptions.None).Length - 1);
    }

    [Theory]
    [InlineData("I11A|25.00||", "vUnComLiq e vProdLiq")]
    [InlineData("I11A||37.50|", "vUnComLiq e vProdLiq")]
    [InlineData("I11A|25.12345678901|37.50|", "casas decimais")]
    public void DeveCriticarParLiquidoIncompletoOuPrecisaoInvalida(string segmento, string erro)
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "I|", segmento));
        Assert.False(resultado.Sucesso);
        Assert.Contains(erro, resultado.MensagemErro);
    }

    [Fact]
    public void DeveCriticarIcmsPrevistoComOutroIcmsNoMesmoItem()
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "N02|", "NB01|0.00|"));
        Assert.False(resultado.Sucesso);
        Assert.Contains("NB01 junto com outro grupo de ICMS", resultado.MensagemErro);
    }

    [Theory]
    [InlineData("YV01|1|TRANSACAO-01|01|99999999000191||", "CNPJBasePSP")]
    [InlineData("YV01|0|TRANSACAO-01|01|99999999000191|99999999|", "nPag")]
    [InlineData("YV01|01|TRANSACAO-01|01|99999999000191|99999999|", "zeros à esquerda")]
    [InlineData("YV01|991|TRANSACAO-01|01|99999999000191|99999999|", "nPag")]
    [InlineData("YV01|1|TRANSACAO-01|AB|99999999000191|99999999|", "tpMeioPgto deve conter dois dígitos")]
    [InlineData("YV01|1|TRANSACAO-01|01|ABCd1234EFGH91|ABCD1234|", "CNPJReceb")]
    [InlineData("YV01|1|TRANSACAO-01|01|ABCD1234EFGH9A|ABCD1234|", "CNPJReceb")]
    [InlineData("YV01|1|TRANSACAO-01|01|ABCD1234EFGH91|ABcD1234|", "CNPJBasePSP")]
    public void DeveCriticarPagamentoIncompletoOuInvalido(string segmento, string erro)
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "YA|", segmento));
        Assert.False(resultado.Sucesso);
        Assert.Contains(erro, resultado.MensagemErro);
    }

    [Theory]
    [InlineData("YV01|1|TRANSACAO-02|03|99999999000191|99999999|", "nPag repetido")]
    [InlineData("YV01|2|TRANSACAO-01|03|99999999000191|99999999|", "idTransacao repetido")]
    public void DeveCriticarIdentificadoresDePagamentoRepetidos(string segundoPagamento, string erro)
    {
        var resultado = Converter(AdicionarApos(MassaBase(), "YA|",
            "YV01|1|TRANSACAO-01|01|99999999000191|99999999|", segundoPagamento));
        Assert.False(resultado.Sucesso);
        Assert.Contains(erro, resultado.MensagemErro);
    }

    [Fact]
    public void DeveCriticarMaisDeNoventaENovePagamentosVinculados()
    {
        var segmentos = Enumerable.Range(1, 100)
            .Select(numero => "YV01|" + numero + "|TRANSACAO-" + numero.ToString("000") +
                "|01|99999999000191|99999999|")
            .ToArray();
        var resultado = Converter(AdicionarApos(MassaBase(), "YA|", segmentos));
        Assert.False(resultado.Sucesso);
        Assert.Contains("no máximo 99 pagamentos", resultado.MensagemErro);
    }
}
