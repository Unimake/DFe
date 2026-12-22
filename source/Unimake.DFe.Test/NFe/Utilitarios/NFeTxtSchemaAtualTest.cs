using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Utilitarios;

/// <summary>Regressões do layout TXT para os campos incorporados ao schema da NF-e.</summary>
[Trait("DFe", "NFe")]
public class NFeTxtSchemaAtualTest
{
    private const string Chave1 = "41261100000000000191550010000000011000000010";
    private const string Chave2 = "41261100000000000191550010000000021000000020";

    private static List<string> Massa() => File.ReadAllLines(Path.Combine(
        Environment.CurrentDirectory, @"NFe\Resources\Txt", "000000001-rtc-zerado-nfe.txt")).ToList();

    private static void InserirApos(List<string> linhas, string prefixo, params string[] segmentos)
    {
        var indice = linhas.FindIndex(linha => linha.StartsWith(prefixo, StringComparison.Ordinal));
        Assert.True(indice >= 0, prefixo);
        linhas.InsertRange(indice + 1, segmentos);
    }

    private static NFeTxtConversaoResultado Converter(List<string> linhas)
    {
        var caminho = Path.GetTempFileName();
        try
        {
            File.WriteAllLines(caminho, linhas);
            return new NFeTxtConverter().Converter(caminho);
        }
        finally
        {
            File.Delete(caminho);
        }
    }

    private static XmlDocument Documento(NFeTxtConversaoResultado resultado)
    {
        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
        return xml;
    }

    [Fact]
    public void NovosSegmentosGeramTagsNaOrdemDoSchema()
    {
        var linhas = Massa();
        InserirApos(linhas, "C05|", "C22|00000000191||", "C23|1|");
        InserirApos(linhas, "E05|", "E06|123456789012|", "E07||00000000000191|");
        InserirApos(linhas, "I|", "I11B|202600000000001|", "I17B|01|00123456789|0|", "I17|2|");
        InserirApos(linhas, "UB12|", "UB15A|0.00|1.25|");
        InserirApos(linhas, "UB55|", "UB55A|1|", "UB116|1.23|4.56|", "UB116A|2026-12-01|",
            "UB120|10.00|04|", "UB120A|0|", $"VC01|{Chave1}|1|", "VC02|2|",
            $"VC01|{Chave2}|2|", "VC02|3|",
            $"VC03|{Chave1}|", $"VC03|{Chave2}|");

        var xml = Documento(Converter(linhas));
        Assert.Equal("00000000191", xml.SelectSingleNode("//*[local-name()='emit']/*[local-name()='gIdentificacaoAdicional']/*[local-name()='CPFAdicional']")?.InnerText);
        Assert.Equal("1", xml.SelectSingleNode("//*[local-name()='gContranotaPR']/*[local-name()='cIndOpCN']")?.InnerText);
        Assert.Equal("123456789012", xml.SelectSingleNode("//*[local-name()='dest']/*[local-name()='cCIBObra']")?.InnerText);
        Assert.Equal("00000000000191", xml.SelectSingleNode("//*[local-name()='dest']/*[local-name()='gIdentificacaoAdicional']/*[local-name()='CNPJAdicional']")?.InnerText);
        Assert.Equal("202600000000001", xml.SelectSingleNode("//*[local-name()='det'][1]/*[local-name()='prod']/*[local-name()='nDPI']")?.InnerText);
        Assert.Equal("01", xml.SelectSingleNode("//*[local-name()='det'][1]/*[local-name()='prod']/*[local-name()='identProd']/*[local-name()='tpIdentProd']")?.InnerText);
        Assert.Equal("0", xml.SelectSingleNode("//*[local-name()='det'][1]/*[local-name()='prod']/*[local-name()='identProd']/*[local-name()='indAutomotor']")?.InnerText);
        Assert.Equal("0.00", xml.SelectSingleNode("//*[local-name()='det'][1]/*[local-name()='imposto']/*[local-name()='IBSCBS']/*[local-name()='gIBSCBS']/*[local-name()='gRedBC']/*[local-name()='vRedBCIBS']")?.InnerText);
        Assert.Equal("1.25", xml.SelectSingleNode("//*[local-name()='gRedBC']/*[local-name()='vRedBCCBS']")?.InnerText);
        Assert.Equal("1", xml.SelectSingleNode("//*[local-name()='gCBS']/*[local-name()='indTransicao408']")?.InnerText);
        Assert.Equal("2026-12-01", xml.SelectSingleNode("//*[local-name()='gEstornoCred']/*[local-name()='dPerda']")?.InnerText);
        Assert.Contains("apropriação", xml.SelectSingleNode("//*[local-name()='gCredPresOper']/*[local-name()='xDecPag']")?.InnerText);
        Assert.Equal("04", xml.SelectSingleNode("//*[local-name()='gCredPresOper']/*[local-name()='cCredPres']")?.InnerText);
        var referencias = xml.SelectNodes("//*[local-name()='det'][1]/*[local-name()='DFeReferenciado']");
        Assert.Equal(2, referencias.Count);
        Assert.Equal("2", referencias[0].SelectSingleNode("*[local-name()='indRefPerda']")?.InnerText);
        Assert.Equal("3", referencias[1].SelectSingleNode("*[local-name()='indRefPerda']")?.InnerText);
        Assert.Equal(2, xml.SelectNodes("//*[local-name()='det'][1]/*[local-name()='gPagAntecipado']/*[local-name()='gRefNFe']").Count);
        Assert.Null(xml.SelectSingleNode("//*[local-name()='det'][2]/*[local-name()='prod']/*[local-name()='nDPI']"));

        var nfe = xml.SelectSingleNode("//*[local-name()='infNFe']");
        var produto = xml.SelectSingleNode("//*[local-name()='det'][1]/*[local-name()='prod']");
        var nomesProduto = produto.ChildNodes.Cast<XmlNode>().Select(no => no.LocalName).ToList();
        Assert.True(nomesProduto.IndexOf("nDPI") < nomesProduto.IndexOf("CFOP"));
        Assert.True(nomesProduto.IndexOf("identProd") > nomesProduto.IndexOf("indTot"));
        Assert.NotNull(nfe);
        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        Assert.Contains("Signature", validacao.ErrorMessage);
        Assert.True(validacao.ErrorMessage.Split(new[] { "Linha:" }, StringSplitOptions.None).Length - 1 == 1,
            validacao.ErrorMessage);
    }

    [Fact]
    public void SegmentosAusentesNaoGeramGruposNovos()
    {
        var xml = Documento(Converter(Massa()));
        foreach (var nome in new[] { "gIdentificacaoAdicional", "gContranotaPR", "cCIBObra", "nDPI", "identProd", "gRedBC", "indTransicao408", "dPerda", "xDecPag", "indRefPerda", "gRefNFe" })
        {
            Assert.Equal(0, xml.GetElementsByTagName(nome, "http://www.portalfiscal.inf.br/nfe").Count);
        }
    }

    [Fact]
    public void I17BRepeteSomenteCodigoDentroDoMesmoProduto()
    {
        var linhas = Massa();
        InserirApos(linhas, "I|0000000101|", "I17B|01|00123456789|0|", "I17B||00987654321||",
            "I17B|01|00112233445|0|");
        InserirApos(linhas, "I|0000057349|", "I17B|02|PRODUTO-02|1|");

        var xml = Documento(Converter(linhas));
        var grupos = xml.GetElementsByTagName("identProd", "http://www.portalfiscal.inf.br/nfe").Cast<XmlElement>().ToArray();
        Assert.Equal(2, grupos.Length);
        Assert.Equal(new[] { "tpIdentProd", "cIdentProd", "cIdentProd", "cIdentProd", "indAutomotor" },
            grupos[0].ChildNodes.Cast<XmlElement>().Select(elemento => elemento.LocalName));
        Assert.Equal(new[] { "01", "00123456789", "00987654321", "00112233445", "0" },
            grupos[0].ChildNodes.Cast<XmlElement>().Select(elemento => elemento.InnerText));
        Assert.Equal(new[] { "02", "PRODUTO-02", "1" },
            grupos[1].ChildNodes.Cast<XmlElement>().Select(elemento => elemento.InnerText));
    }

    [Theory]
    [InlineData(500)]
    [InlineData(501)]
    public void I17BRespeitaLimiteDeCodigosPorProduto(int quantidade)
    {
        var linhas = Massa();
        InserirApos(linhas, "I|", Enumerable.Range(1, quantidade).Select(i => $"I17B||COD{i:D3}||").ToArray());

        var resultado = Converter(linhas);
        if (quantidade == 500)
        {
            Assert.Equal(500, Documento(resultado).GetElementsByTagName("cIdentProd", "http://www.portalfiscal.inf.br/nfe").Count);
        }
        else
        {
            Assert.False(resultado.Sucesso);
            Assert.Contains("500 códigos cIdentProd por item", resultado.MensagemErro);
        }
    }

    [Theory]
    [InlineData("I17B|02|COD2||", "tpIdentProd")]
    [InlineData("I17B||COD2|1|", "indAutomotor")]
    public void I17BRejeitaDadosContraditoriosNoMesmoProduto(string segmento, string campo)
    {
        var linhas = Massa();
        InserirApos(linhas, "I|", "I17B|01|COD1|0|", segmento);

        var resultado = Converter(linhas);
        Assert.False(resultado.Sucesso);
        Assert.Contains("I17B: " + campo, resultado.MensagemErro);
    }

    [Fact]
    public void TransferenciaDeCreditoExigeCompetenciaEGeraXmlValido()
    {
        var linhas = Massa();
        var indice = linhas.FindIndex(linha => linha.StartsWith("UB12|", StringComparison.Ordinal));
        Assert.True(indice >= 0);
        linhas.RemoveRange(indice + 1, 4);
        InserirApos(linhas, "UB12|", "UB106|1.00|2.00|2026-12|");

        var xml = Documento(Converter(linhas));
        var grupo = xml.SelectSingleNode("//*[local-name()='det'][1]/*[local-name()='imposto']/*[local-name()='IBSCBS']/*[local-name()='gTransfCred']");
        Assert.NotNull(grupo);
        Assert.Equal(new[] { "competApur", "vIBS", "vCBS" },
            grupo.ChildNodes.Cast<XmlNode>().Select(no => no.LocalName).ToArray());
        Assert.Equal("2026-12", grupo.FirstChild.InnerText);

        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        Assert.Contains("Signature", validacao.ErrorMessage);
        Assert.True(validacao.ErrorMessage.Split(new[] { "Linha:" }, StringSplitOptions.None).Length - 1 == 1,
            validacao.ErrorMessage);
    }

    [Theory]
    [InlineData("C22|00000000191|00000000000191|", "C22")]
    [InlineData("C22|||", "C22")]
    [InlineData("C23|6|", "C23")]
    [InlineData("E06|123|", "cCIBObra")]
    [InlineData("I11B|192600000000001|", "I11B")]
    [InlineData("I17B|06|ABC|0|", "I17B")]
    [InlineData("I17B|01|X|0|", "I17B")]
    [InlineData("UB15A|||", "UB15A")]
    [InlineData("UB55A|2|", "UB55A")]
    [InlineData("UB116A|2026-12-01|", "UB116A")]
    [InlineData("UB120A|0|", "UB120A")]
    [InlineData("UB120|10.00|4|", "cCredPres")]
    [InlineData("VC02|1|", "VC02")]
    [InlineData("VC03|ABC|", "refNFe")]
    public void CriticaNovosSegmentosIncorretos(string segmento, string erro)
    {
        var linhas = Massa();
        var prefixo = segmento.StartsWith("C", StringComparison.Ordinal) ? "C05|" :
            segmento.StartsWith("E", StringComparison.Ordinal) ? "E05|" :
            segmento.StartsWith("I", StringComparison.Ordinal) ? "I|" : "UB55|";
        InserirApos(linhas, prefixo, segmento);
        var resultado = Converter(linhas);
        Assert.False(resultado.Sucesso);
        Assert.Contains(erro, resultado.MensagemErro);
    }

    [Theory]
    [InlineData("UB106|1.00|2.00||")]
    [InlineData("UB106|1.00|2.00|2026-13|")]
    public void Ub106ExigeCompetenciaValida(string segmento)
    {
        var linhas = Massa();
        InserirApos(linhas, "UB55|", segmento);
        var resultado = Converter(linhas);
        Assert.False(resultado.Sucesso);
        Assert.Contains("competApur", resultado.MensagemErro);
    }
}
