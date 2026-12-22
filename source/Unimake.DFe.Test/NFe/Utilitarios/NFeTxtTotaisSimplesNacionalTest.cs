using System;
using System.IO;
using System.Linq;
using System.Collections.Generic;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Utilitarios;

/// <summary>
/// Protege a presença dos grupos opcionais de totais IBS/CBS no TXT de NF-e e NFC-e.
/// </summary>
[Trait("DFe", "NFe")]
public class NFeTxtTotaisSimplesNacionalTest
{
    private static string[] MassaBase() => File.ReadAllLines(Path.Combine(Environment.CurrentDirectory,
        @"NFe\Resources\Txt", "000024855-simples-nacional-totais-nfe.txt"));

    private static string[] MassaDevAnonimizada() => File.ReadAllLines(Path.Combine(Environment.CurrentDirectory,
        @"NFe\Resources\Txt", "000013186-simples-nacional-sem-ub12-nfe.txt"));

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

    private static XmlDocument XmlGerado(string[] linhas)
    {
        var resultado = Converter(linhas);
        Assert.True(resultado.Sucesso, resultado.MensagemErro);
        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
        return xml;
    }

    private static XmlNode Total(XmlDocument xml) =>
        xml.SelectSingleNode("//*[local-name()='total']/*[local-name()='IBSCBSTot']");

    private static void ValidarContraSchema(XmlDocument xml)
    {
        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        Assert.Contains("Signature", validacao.ErrorMessage);
        Assert.Equal(1, validacao.ErrorMessage.Split(new[] { "Linha:" }, StringSplitOptions.None).Length - 1);
    }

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

    [Fact]
    public void Ub132SemUb12DeveCriticarDadosObrigatoriosDoGrupoIbsCbs()
    {
        var resultado = Converter(MassaDevAnonimizada());
        Assert.False(resultado.Sucesso);
        Assert.Contains("UB132", resultado.MensagemErro);
        Assert.Contains("UB12", resultado.MensagemErro);
    }

    [Fact]
    public void MassaDevComUb12DeveGerarTributacaoSimplesNacionalDoItemETotal()
    {
        var linhas = AdicionarApos(MassaDevAnonimizada(), "NA|", "UB12|000|000001|");
        linhas = AdicionarApos(linhas, "W02|", "W34|0.00|");

        var xml = XmlGerado(linhas);
        var tributo = xml.SelectSingleNode("//*[local-name()='det']/*[local-name()='imposto']/*[local-name()='IBSCBS']");
        Assert.NotNull(tributo);
        Assert.Equal("000", tributo.SelectSingleNode("*[local-name()='CST']")?.InnerText);
        Assert.Equal("000001", tributo.SelectSingleNode("*[local-name()='cClassTrib']")?.InnerText);
        Assert.Null(tributo.SelectSingleNode("*[local-name()='gIBSCBS']"));
        Assert.Equal("0.0156", tributo.SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='gIBSSN']/*[local-name()='pIBSSN']")?.InnerText);
        Assert.Equal("0.02", tributo.SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='gIBSSN']/*[local-name()='vIBSSN']")?.InnerText);
        Assert.Equal("1.4104", tributo.SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='gCBSSN']/*[local-name()='pCBSSN']")?.InnerText);
        Assert.Equal("1.41", tributo.SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='gCBSSN']/*[local-name()='vCBSSN']")?.InnerText);
        Assert.Equal("0.02", Total(xml).SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='vIBSSN']")?.InnerText);
        Assert.Equal("1.41", Total(xml).SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='vCBSSN']")?.InnerText);
        ValidarContraSchema(xml);
    }

    [Fact]
    public void Crt1SemRegimeRegularDeveCriticarGrupoRegularApartirDaVigencia()
    {
        var linhas = AdicionarTotaisRegulares(MassaBase());
        linhas = linhas.Where(linha => !new[] { "I17A|", "UB132|", "W59F|" }
            .Any(prefixo => linha.StartsWith(prefixo, StringComparison.Ordinal))).ToArray();
        linhas = AlterarDataEmissao(linhas, "2026-12-14");
        linhas = AlterarAmbiente(linhas, "1");

        var resultado = Converter(linhas);
        Assert.False(resultado.Sucesso);
        Assert.Contains("CRT=1", resultado.MensagemErro);
        Assert.Contains("gIBSCBS", resultado.MensagemErro);
        Assert.Contains("C21|1|", resultado.MensagemErro);
    }

    [Fact]
    public void Crt1SemRegimeRegularDeveCriticarGrupoRegularMesmoComZeroExplicito()
    {
        var linhas = AdicionarApos(MassaBase(), "UB12|", "UB15|0.00|0.00|");

        var resultado = Converter(linhas);
        Assert.False(resultado.Sucesso);
        Assert.Contains("gIBSCBS", resultado.MensagemErro);
    }

    [Fact]
    public void Crt1EmHomologacaoDeveCriticarGrupoRegularAntesDaVigenciaEmProducao()
    {
        var resultado = Converter(AdicionarTotaisRegulares(MassaBase()));
        Assert.False(resultado.Sucesso);
        Assert.Contains("CRT=1", resultado.MensagemErro);
        Assert.Contains("gIBSCBS", resultado.MensagemErro);
    }

    [Theory]
    [InlineData("4", "", "")]
    [InlineData("5", "", "03")]
    [InlineData("5", "", "06")]
    [InlineData("6", "09", "")]
    public void DevolucaoOuRetornoPorRecusaDevePermitirIbsCbsEspelhado(string finalidade, string debito, string credito)
    {
        var linhas = AlterarFinalidade(AdicionarTotaisRegulares(MassaBase()), finalidade, debito, credito);
        var xml = XmlGerado(linhas);

        Assert.NotNull(xml.SelectSingleNode("//*[local-name()='det']/*[local-name()='imposto']/*[local-name()='IBSCBS']/*[local-name()='gIBSCBS']"));
        Assert.Equal(finalidade, xml.SelectSingleNode("//*[local-name()='ide']/*[local-name()='finNFe']")?.InnerText);
        ValidarContraSchema(xml);
    }

    [Theory]
    [InlineData("5", "", "04")]
    [InlineData("6", "04", "")]
    public void OutrasNotasDeCreditoOuDebitoContinuamCriticandoIbsCbsRegular(string finalidade, string debito, string credito)
    {
        var linhas = AlterarFinalidade(AdicionarTotaisRegulares(MassaBase()), finalidade, debito, credito);
        var resultado = Converter(linhas);

        Assert.False(resultado.Sucesso);
        Assert.Contains("gIBSCBS", resultado.MensagemErro);
    }

    [Theory]
    [InlineData("2")]
    [InlineData("3")]
    [InlineData("4")]
    public void Crt1DeveCriticarCodigoC21DeOutroRegime(string codigo)
    {
        var linhas = AdicionarApos(AdicionarTotaisRegulares(MassaBase()), "C|", "C21|" + codigo + "|");

        var resultado = Converter(linhas);
        Assert.False(resultado.Sucesso);
        Assert.Contains("C21|" + codigo + "|", resultado.MensagemErro);
        Assert.Contains("CRT=1", resultado.MensagemErro);
    }

    [Fact]
    public void Crt1AntesDaVigenciaDevePreservarConversaoComGrupoRegular()
    {
        var linhas = AlterarAmbiente(AdicionarTotaisRegulares(MassaBase()), "1");
        var xml = XmlGerado(linhas);
        Assert.NotNull(xml.SelectSingleNode("//*[local-name()='det']/*[local-name()='imposto']/*[local-name()='IBSCBS']/*[local-name()='gIBSCBS']"));
        ValidarContraSchema(xml);
    }

    [Fact]
    public void Crt2SemRegimeRegularDeveAceitarGrupoRegularApartirDaVigencia()
    {
        var linhas = AdicionarTotaisRegulares(MassaBase());
        linhas = AlterarDataEmissao(linhas, "2026-12-14");
        var indiceC = Array.FindIndex(linhas, linha => linha.StartsWith("C|", StringComparison.Ordinal));
        linhas[indiceC] = linhas[indiceC].Substring(0, linhas[indiceC].Length - 2) + "2|";

        var xml = XmlGerado(linhas);
        Assert.NotNull(xml.SelectSingleNode("//*[local-name()='det']/*[local-name()='imposto']/*[local-name()='IBSCBS']/*[local-name()='gIBSCBS']"));
        ValidarContraSchema(xml);
    }

    private static string[] AlterarDataEmissao(string[] linhas, string data)
    {
        var indice = Array.FindIndex(linhas, linha => linha.StartsWith("B|", StringComparison.Ordinal));
        linhas[indice] = linhas[indice].Replace("2026-11-30", data);
        return linhas;
    }

    private static string[] AlterarAmbiente(string[] linhas, string ambiente)
    {
        var indice = Array.FindIndex(linhas, linha => linha.StartsWith("B|", StringComparison.Ordinal));
        var campos = linhas[indice].Split('|');
        campos[15] = ambiente;
        linhas[indice] = string.Join("|", campos);
        return linhas;
    }

    private static string[] AlterarFinalidade(string[] linhas, string finalidade, string debito, string credito)
    {
        var indice = Array.FindIndex(linhas, linha => linha.StartsWith("B|", StringComparison.Ordinal));
        var campos = linhas[indice].Split('|');
        campos[16] = finalidade;
        if (debito.Length == 0 && credito.Length == 0)
        {
            linhas[indice] = string.Join("|", campos);
            return linhas;
        }

        // A massa usa o B com indIntermed: acrescenta apenas os tipos de débito/crédito.
        var camposNovos = campos.Take(17).Concat(new[] { debito, credito })
            .Concat(campos.Skip(17));
        linhas[indice] = string.Join("|", camposNovos);
        return linhas;
    }

    [Theory]
    [InlineData("1450.00")]
    [InlineData("0.00")]
    public void Crt1SemRegimeRegularDeveGerarSomenteTotalSimplesNacional(string baseInformada)
    {
        var linhas = MassaBase();
        linhas = AlterarDataEmissao(linhas, "2026-12-14");
        var indice = Array.FindIndex(linhas, linha => linha.StartsWith("W34|", StringComparison.Ordinal));
        linhas[indice] = "W34|" + baseInformada + "|";

        var xml = XmlGerado(linhas);
        var total = Total(xml);
        Assert.NotNull(total);
        Assert.Equal(baseInformada, total.SelectSingleNode("*[local-name()='vBCIBSCBS']")?.InnerText);
        Assert.Null(total.SelectSingleNode("*[local-name()='gIBS']"));
        Assert.Null(total.SelectSingleNode("*[local-name()='gCBS']"));
        Assert.Equal("0.26", total.SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='vIBSSN']")?.InnerText);
        Assert.Equal("24.35", total.SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='vCBSSN']")?.InnerText);
        Assert.Empty(xml.SelectNodes("//*[local-name()='det']/*[local-name()='imposto']/*[local-name()='IBSCBS']/*[local-name()='gIBSCBS']").Cast<XmlNode>());

        ValidarContraSchema(xml);
    }

    [Theory]
    [InlineData("55", null, null)]
    [InlineData("55", "W34||", null)]
    [InlineData("55", "W34|0.00|", "0.00")]
    [InlineData("65", null, null)]
    [InlineData("65", "W34||", null)]
    [InlineData("65", "W34|0.00|", "0.00")]
    public void W34DistingueAusenciaDeZeroEmNFeENFCe(string modelo, string segmento, string esperado)
    {
        var linhas = MassaBase().ToList();
        var indiceB = linhas.FindIndex(linha => linha.StartsWith("B|", StringComparison.Ordinal));
        linhas[indiceB] = linhas[indiceB].Replace("|55|1|24855|", $"|{modelo}|1|24855|");
        var indiceW34 = linhas.FindIndex(linha => linha.StartsWith("W34|", StringComparison.Ordinal));
        linhas.RemoveAt(indiceW34);
        if (segmento != null)
        {
            linhas.Insert(indiceW34, segmento);
        }

        var xml = XmlGerado(linhas.ToArray());
        Assert.Equal(modelo, xml.SelectSingleNode("//*[local-name()='ide']/*[local-name()='mod']")?.InnerText);
        var total = Total(xml);
        Assert.NotNull(total);
        Assert.Equal(esperado, total.SelectSingleNode("*[local-name()='vBCIBSCBS']")?.InnerText);
        Assert.NotNull(total.SelectSingleNode("*[local-name()='gTribSN']"));
        ValidarContraSchema(xml);
    }

    [Fact]
    public void AlterarW34NaoDeveAlterarOutrosGruposDoXml()
    {
        var original = MassaBase();
        var baseZero = MassaBase();
        baseZero[Array.FindIndex(baseZero, linha => linha.StartsWith("W34|", StringComparison.Ordinal))] = "W34|0.00|";
        var xmlOriginal = XmlGerado(original);
        var xmlBaseZero = XmlGerado(baseZero);

        Assert.Equal("1450.00", Total(xmlOriginal).SelectSingleNode("*[local-name()='vBCIBSCBS']")?.InnerText);
        Assert.Equal("0.00", Total(xmlBaseZero).SelectSingleNode("*[local-name()='vBCIBSCBS']")?.InnerText);
        Total(xmlOriginal).SelectSingleNode("*[local-name()='vBCIBSCBS']").InnerText = "0.00";
        Assert.Equal(xmlOriginal.OuterXml, xmlBaseZero.OuterXml);
    }

    [Fact]
    public void TotaisExplicitamenteZeradosDevemPreservarGruposIbsCbsMonofasiaEEstorno()
    {
        var linhas = AdicionarApos(MassaBase(), "W34|",
            "W36|0.00|0.00|0.00|", "W37|0.00|0.00|0.00|",
            "W42|0.00|0.00|0.00|", "W50|0.00|0.00|0.00|0.00|0.00|",
            "W57|0.00|0.00|0.00|0.00|0.00|0.00|", "W59e|0.00|0.00|");
        var xml = XmlGerado(linhas);
        var total = Total(xml);
        Assert.NotNull(total.SelectSingleNode("*[local-name()='gIBS']"));
        Assert.NotNull(total.SelectSingleNode("*[local-name()='gCBS']"));
        Assert.NotNull(total.SelectSingleNode("*[local-name()='gMono']"));
        Assert.NotNull(total.SelectSingleNode("*[local-name()='gEstornoCred']"));
        Assert.Equal("0.00", total.SelectSingleNode("*[local-name()='gIBS']/*[local-name()='vIBS']")?.InnerText);
        Assert.Equal("0.00", total.SelectSingleNode("*[local-name()='gCBS']/*[local-name()='vCBS']")?.InnerText);
        Assert.Equal("0.00", total.SelectSingleNode("*[local-name()='gMono']/*[local-name()='vIBSMono']")?.InnerText);
        Assert.Equal("0.00", total.SelectSingleNode("*[local-name()='gEstornoCred']/*[local-name()='vIBSEstCred']")?.InnerText);
        ValidarContraSchema(xml);
    }

    [Theory]
    [InlineData("W59e|||", false)]
    [InlineData("W59e|0.00|0.00|", true)]
    [InlineData("W59e||0.00|", true)]
    public void EstornoDeCreditoDeveDistinguirCamposVaziosDeZeroInformado(string segmento, bool gerarGrupo)
    {
        var xml = XmlGerado(AdicionarApos(MassaBase(), "W34|", segmento));
        var estorno = Total(xml).SelectSingleNode("*[local-name()='gEstornoCred']");
        Assert.Equal(gerarGrupo, estorno != null);
        if (gerarGrupo)
        {
            Assert.Equal("0.00", estorno.SelectSingleNode("*[local-name()='vIBSEstCred']")?.InnerText);
            Assert.Equal("0.00", estorno.SelectSingleNode("*[local-name()='vCBSEstCred']")?.InnerText);
        }
        ValidarContraSchema(xml);
    }

    [Fact]
    public void Crt1ComRegimeRegularDeveManterTotaisIbsCbsSemTributacaoSimples()
    {
        var linhas = AdicionarApos(MassaBase(), "C|", "C21|1|");
        linhas = linhas.Where(linha => !linha.StartsWith("UB132|", StringComparison.Ordinal) &&
            !linha.StartsWith("W59F|", StringComparison.Ordinal)).ToArray();
        linhas = AdicionarTotaisRegulares(linhas);
        linhas = AlterarDataEmissao(linhas, "2026-12-14");
        var xml = XmlGerado(linhas);
        Assert.Equal("1", xml.SelectSingleNode("//*[local-name()='emit']/*[local-name()='tpRegimeIBSCBS']")?.InnerText);
        Assert.NotNull(Total(xml).SelectSingleNode("*[local-name()='gIBS']"));
        Assert.NotNull(Total(xml).SelectSingleNode("*[local-name()='gCBS']"));
        Assert.Null(Total(xml).SelectSingleNode("*[local-name()='gTribSN']"));
        ValidarContraSchema(xml);
    }

    [Fact]
    public void Crt2SemRegimeRegularDeveAceitarTotaisRegularesESimples()
    {
        var linhas = MassaBase();
        var indiceC = Array.FindIndex(linhas, linha => linha.StartsWith("C|", StringComparison.Ordinal));
        linhas[indiceC] = linhas[indiceC].Substring(0, linhas[indiceC].Length - 2) + "2|";
        linhas[Array.FindIndex(linhas, linha => linha.StartsWith("UB132|", StringComparison.Ordinal))] = "UB132|||1.68|24.35|";
        linhas[Array.FindIndex(linhas, linha => linha.StartsWith("W59F|", StringComparison.Ordinal))] = "W59F|0.00|24.35|";
        linhas = AdicionarTotaisRegulares(linhas);
        var xml = XmlGerado(linhas);
        Assert.NotNull(Total(xml).SelectSingleNode("*[local-name()='gIBS']"));
        Assert.NotNull(Total(xml).SelectSingleNode("*[local-name()='gCBS']"));
        Assert.Equal("24.35", Total(xml).SelectSingleNode("*[local-name()='gTribSN']/*[local-name()='vCBSSN']")?.InnerText);
        ValidarContraSchema(xml);
    }

    [Fact]
    public void Crt3DeveManterTotaisRegularesSemGrupoSimples()
    {
        var linhas = MassaBase();
        var indiceC = Array.FindIndex(linhas, linha => linha.StartsWith("C|", StringComparison.Ordinal));
        linhas[indiceC] = linhas[indiceC].Substring(0, linhas[indiceC].Length - 2) + "3|";
        linhas = linhas.Where(linha => !linha.StartsWith("UB132|", StringComparison.Ordinal) &&
            !linha.StartsWith("W59F|", StringComparison.Ordinal) && !linha.StartsWith("I17A|", StringComparison.Ordinal)).ToArray();
        linhas = AdicionarTotaisRegulares(linhas);
        var xml = XmlGerado(linhas);
        Assert.NotNull(Total(xml).SelectSingleNode("*[local-name()='gIBS']"));
        Assert.NotNull(Total(xml).SelectSingleNode("*[local-name()='gCBS']"));
        Assert.Null(Total(xml).SelectSingleNode("*[local-name()='gTribSN']"));
        ValidarContraSchema(xml);
    }

    [Fact]
    public void Crt4SemIbsCbsDeveOmitirGrupoDeTotaisInteiro()
    {
        var linhas = MassaBase();
        var indiceC = Array.FindIndex(linhas, linha => linha.StartsWith("C|", StringComparison.Ordinal));
        linhas[indiceC] = linhas[indiceC].Substring(0, linhas[indiceC].Length - 2) + "4|";
        linhas = linhas.Where(linha => !new[] { "I17A|", "UB12|", "UB132|", "W34|", "W59F|" }
            .Any(prefixo => linha.StartsWith(prefixo, StringComparison.Ordinal))).ToArray();
        var xml = XmlGerado(linhas);
        Assert.Null(Total(xml));
        ValidarContraSchema(xml);
    }

    [Fact]
    public void NfceCrt1SemRegimeRegularTambemDeveOmitirTotaisNaoInformados()
    {
        var linhas = MassaBase();
        var indiceB = Array.FindIndex(linhas, linha => linha.StartsWith("B|", StringComparison.Ordinal));
        linhas[indiceB] = linhas[indiceB].Replace("|55|1|24855|", "|65|1|24855|");
        var xml = XmlGerado(linhas);
        Assert.Equal("65", xml.SelectSingleNode("//*[local-name()='ide']/*[local-name()='mod']")?.InnerText);
        Assert.Null(Total(xml).SelectSingleNode("*[local-name()='gIBS']"));
        Assert.Null(Total(xml).SelectSingleNode("*[local-name()='gCBS']"));
        ValidarContraSchema(xml);
    }

    private static string[] AdicionarTotaisRegulares(string[] linhas)
    {
        linhas = AdicionarApos(linhas, "UB12|", "UB15|1450.00|1.45|",
            "UB17|0.1000|0.0000|0.00|0.00|0.0000|0.0000|1.45|",
            "UB36|0.0000|0.0000|0.00|0.00|0.0000|0.0000|0.00|",
            "UB55|0.9000|0.0000|0.00|0.00|0.0000|0.0000|13.05|");
        return AdicionarApos(linhas, "W34|", "W36|1.45|0.00|0.00|", "W37|0.00|0.00|1.45|",
            "W42|0.00|0.00|0.00|", "W50|0.00|0.00|13.05|0.00|0.00|");
    }
}
