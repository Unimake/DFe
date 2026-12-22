using System;
using System.IO;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml.NFe;
using Unimake.Business.DFe.Xml.NFe.Txt;
using Xunit;

namespace Unimake.DFe.Test.NFe.Utilitarios;

[Trait("DFe", "NFe")]
public class ConversoresTxtLegadoTest
{
    private static TxtConversaoContexto Contexto => new() { TipoAmbiente = TipoAmbiente.Homologacao, CodigoUF = UFBrasil.PR, Modelo = ModeloDFe.NFe, TipoEmissao = TipoEmissao.Normal };

    [Theory]
    [InlineData("tpAmb|2\r\ncUF|41\r\nversao|4.00", "consStatServ")]
    [InlineData("tpAmb|2\r\nchNFe|41260812345678000195550010000000011000000010\r\nversao|4.00", "consSitNFe")]
    [InlineData("UF|PR\r\nCNPJ|12345678000195\r\nversao|2.00", "ConsCad")]
    public void ConvertePedidosSimples(string txt, string raiz)
    {
        var arquivo = Criar(txt);
        try
        {
            var resultado = raiz switch
            {
                "consStatServ" => new ConsultaStatusTxtConverter().Converter(arquivo, Contexto),
                "consSitNFe" => new ConsultaSituacaoTxtConverter().Converter(arquivo, Contexto),
                _ => new ConsultaCadastroTxtConverter().Converter(arquivo, Contexto)
            };
            Assert.True(resultado.Sucesso);
            Assert.Contains("<" + raiz, resultado.Xml);
        }
        finally { File.Delete(arquivo); }
    }

    [Fact]
    public void ConverteRetornoSituacaoSemProtocoloPelosDadosDaRaiz()
    {
        const string xml = "<retConsSitNFe versao=\"4.00\" xmlns=\"http://www.portalfiscal.inf.br/nfe\"><tpAmb>2</tpAmb><verAplic>PR-v4_9_87-2</verAplic><cStat>526</cStat><xMotivo>Consulta a uma Chave de Acesso muito antiga</xMotivo><cUF>41</cUF><dhRecbto>2026-08-22T22:57:16-03:00</dhRecbto><chNFe>41170712345678000123550010000000011000000010</chNFe></retConsSitNFe>";

        var retorno = new ConsultaSituacaoTxtConverter().ConverterRetorno(xml);

        Assert.Equal("2;526;Consulta a uma Chave de Acesso muito antiga;41;2026-08-22T22:57:16-03:00;0;\r\n", retorno);
    }

    [Fact]
    public void ConverteRetornoSituacaoComProtocoloSemDuplicarDadosDaRaiz()
    {
        const string xml = """<retConsSitNFe versao="4.00" xmlns="http://www.portalfiscal.inf.br/nfe"><tpAmb>2</tpAmb><verAplic>TESTE</verAplic><cStat>100</cStat><xMotivo>Consulta processada</xMotivo><cUF>41</cUF><dhRecbto>2026-08-22T22:57:16-03:00</dhRecbto><chNFe>41170712345678000123550010000000011000000010</chNFe><protNFe versao="4.00"><infProt><tpAmb>2</tpAmb><verAplic>TESTE</verAplic><chNFe>41170712345678000123550010000000011000000010</chNFe><dhRecbto>2026-08-22T22:57:16-03:00</dhRecbto><nProt>141260000000001</nProt><cStat>100</cStat><xMotivo>Autorizado o uso da NF-e</xMotivo></infProt></protNFe></retConsSitNFe>""";

        var retorno = new ConsultaSituacaoTxtConverter().ConverterRetorno(xml);

        Assert.Equal("2;100;Autorizado o uso da NF-e;2026-08-22T22:57:16-03:00;141260000000001;\r\n", retorno);
    }

    [Fact]
    public void ConverteConsultaGtin()
    {
        var arquivo = Criar("GTIN|7891234567895\r\nversao|1.00");
        try
        {
            var resultado = new Unimake.Business.DFe.Xml.CCG.ConsultaGTINTxtConverter().Converter(arquivo, Contexto);
            Assert.True(resultado.Sucesso);
            Assert.Contains("<consGTIN", resultado.Xml);
            Assert.Contains("<GTIN>7891234567895</GTIN>", resultado.Xml);
        }
        finally { File.Delete(arquivo); }
    }

    [Fact]
    public void ConverteGeracaoDeChavePreservandoContratoLegado()
    {
        var arquivo = Criar("nNF|104\r\ncNF|67182188\r\nserie|1\r\nAAMM|0310\r\nCNPJ|12345678000195\r\nmod|55");
        try
        {
            var resultado = new Unimake.Business.DFe.Xml.DFe.GerarChaveDFeTxtConverter().Converter(arquivo, Contexto);

            Assert.True(resultado.Sucesso);
            Assert.Equal(
                "<gerarChave><UF>41</UF><tpEmis>1</tpEmis><nNF>104</nNF><cNF>67182188</cNF><serie>1</serie><AAMM>0310</AAMM><CNPJ>12345678000195</CNPJ><mod>55</mod></gerarChave>",
                resultado.Xml);
        }
        finally { File.Delete(arquivo); }
    }

    [Fact]
    public void ConverteRetornoDaGeracaoDeChaveParaTxt()
    {
        const string chave = "51031012345678000195550010000001041671821883";
        var retorno = new Unimake.Business.DFe.Xml.DFe.GerarChaveDFeTxtConverter()
            .ConverterRetorno("<retGerarChave><chaveNFe>" + chave + "</chaveNFe></retGerarChave>");

        Assert.Equal(chave, retorno);
    }

    [Fact]
    public void ConverteInutilizacao()
    {
        var arquivo = Criar("ano|26\r\nCNPJ|12345678000195\r\nserie|1\r\nnNFIni|10\r\nnNFFin|12\r\nxJust|Justificativa sintética válida para inutilização\r\n");
        try
        {
            var resultado = new InutilizacaoTxtConverter().Converter(arquivo, Contexto);
            Assert.True(resultado.Sucesso);
            Assert.Contains("<inutNFe", resultado.Xml);
            Assert.Contains("<nNFIni>10</nNFIni>", resultado.Xml);
        }
        finally { File.Delete(arquivo); }
    }

    [Theory]
    [InlineData(true, "chNFe|41260812345678000195550010000000011000000010", "consChNFe")]
    [InlineData(false, "ultNSU|000000000000001", "distNSU")]
    public void ConverteDistribuicaoNFeECTe(bool nfe, string consulta, string grupo)
    {
        var arquivo = Criar("tpAmb|2\r\ncUFAutor|41\r\nCNPJ|12345678000195\r\n" + consulta);
        try
        {
            var resultado = nfe
                ? new DistribuicaoDFeTxtConverter().Converter(arquivo, Contexto)
                : new Unimake.Business.DFe.Xml.CTe.DistribuicaoDFeTxtConverter().Converter(arquivo, Contexto);
            Assert.True(resultado.Sucesso);
            Assert.Contains("<distDFeInt", resultado.Xml);
            Assert.Contains("<" + grupo + ">", resultado.Xml);
        }
        finally { File.Delete(arquivo); }
    }

    [Fact]
    public void ConverteRetornoStatusNaOrdemLegada()
    {
        const string xml = "<retConsStatServ><tpAmb>2</tpAmb><cStat>107</cStat><xMotivo>Servico em operacao</xMotivo><cUF>41</cUF><dhRecbto>2026-08-22T10:00:00-03:00</dhRecbto><tMed>1</tMed></retConsStatServ>";
        Assert.Equal("2;107;Servico em operacao;41;2026-08-22T10:00:00-03:00;1;\r\n", new ConsultaStatusTxtConverter().ConverterRetorno(xml));
    }

    [Fact]
    public void ConverteLoteDeEventosNoRetorno()
    {
        const string xml = "<retEnvEvento><retEvento><infEvento><tpAmb>2</tpAmb><cOrgao>41</cOrgao><cStat>135</cStat><xMotivo>Registrado</xMotivo><chNFe>41260812345678000195550010000000011000000010</chNFe><tpEvento>110110</tpEvento><xEvento>CCe</xEvento><nSeqEvento>1</nSeqEvento><CNPJDest>12345678000195</CNPJDest><dhRegEvento>2026-08-22T10:00:00-03:00</dhRegEvento><nProt>1</nProt></infEvento></retEvento></retEnvEvento>";
        var retorno = new EventoTxtConverter().ConverterRetorno(xml);
        Assert.Contains("2;41;135;Registrado;", retorno);
        Assert.EndsWith(";1;\r\n", retorno);
    }

    [Fact]
    public void ConverteDoisEventosPreservandoOsRespectivosDados()
    {
        const string chave1 = "41260812345678000195550010000000011000000010";
        const string chave2 = "41260812345678000195550010000000021000000020";
        var arquivo = Criar(
            "idLote|1\r\nevento|1\r\nCNPJ|12345678000195\r\nchNFe|" + chave1 + "\r\ntpEvento|210210\r\n"
            + "evento|2\r\nCNPJ|12345678000195\r\nchNFe|" + chave2 + "\r\ntpEvento|210220\r\n");
        try
        {
            var resultado = new EventoTxtConverter().Converter(arquivo, Contexto);
            Assert.Equal(2, resultado.Xml.Split(new[] { "<evento " }, StringSplitOptions.None).Length - 1);
            Assert.Contains(chave1, resultado.Xml);
            Assert.Contains(chave2, resultado.Xml);
            Assert.Contains("<tpEvento>210210</tpEvento>", resultado.Xml);
            Assert.Contains("<tpEvento>210220</tpEvento>", resultado.Xml);
        }
        finally { File.Delete(arquivo); }
    }

    [Fact]
    public void ConverteEvento110300EValidaDetalheNoSchema()
    {
        var arquivo = Criar("idLote|1\r\nevento|1\r\nCNPJ|00000000000191\r\nchNFe|41261000000000000191550010000000011000000010\r\n" +
            "dhEvento|2026-10-26T10:00:00-03:00\r\ntpEvento|110300\r\ncOrgaoAutor|41\r\ntpAutor|1\r\n" +
            "verAplic|TESTE & XML\r\nnProt|141260000000001\r\ngPgto.idTransacao|TESTE&TRANSACAO\r\n" +
            "gPgto.tpMeioPgto|01\r\ngPgto.CNPJReceb|00000000000191\r\ngPgto.CNPJBasePSP|00000000\r\n");
        try
        {
            var resultado = new EventoTxtConverter().Converter(arquivo, Contexto);
            var documento = new XmlDocument();
            documento.LoadXml(resultado.Xml);
            var detalhe = (XmlElement)documento.GetElementsByTagName("detEvento")[0];
            Assert.Equal("Vinculação Pagamento", detalhe.GetElementsByTagName("descEvento")[0].InnerText);
            Assert.Equal("TESTE&TRANSACAO", ((XmlElement)detalhe.GetElementsByTagName("gPgto")[0]).GetAttribute("idTransacao"));
            Assert.Equal("TESTE & XML", detalhe.GetElementsByTagName("verAplic")[0].InnerText);
            Assert.Equal("01", detalhe.GetElementsByTagName("tpMeioPgto")[0].InnerText);
            var validar = new ValidarSchema();
            var detalheIsolado = new XmlDocument();
            detalheIsolado.AppendChild(detalheIsolado.ImportNode(detalhe, true));
            validar.Validar(detalheIsolado, "NFe.e110300_v1.00.xsd", "http://www.portalfiscal.inf.br/nfe");
            Assert.True(validar.Success, validar.ErrorMessage);
        }
        finally { File.Delete(arquivo); }
    }

    [Fact]
    public void Evento110300AceitaPipeFinalEDataHoraEmColunasSeparadas()
    {
        const string conteudo = "idLote|1\r\nevento|1\r\nCNPJ|00000000000191\r\n" +
            "chNFe|41261000000000000191550010000000011000000010\r\n" +
            "dhEvento|2026-10-26T10:00:00-03:00\r\ntpEvento|110300\r\n" +
            "cOrgaoAutor|41\r\ntpAutor|1\r\nverAplic|TESTE\r\nnProt|141260000000001\r\n" +
            "gPgto.idTransacao|TRANSACAO-TESTE\r\ngPgto.tpMeioPgto|01\r\n" +
            "gPgto.CNPJReceb|00000000000191\r\ngPgto.CNPJBasePSP|00000000";
        var arquivoPadrao = Criar(conteudo);
        var arquivoLegado = Criar(conteudo.Replace("dhEvento|2026-10-26T10:00:00-03:00", "dhEvento|2026-10-26|10:00:00-03:00")
            .Replace("\r\n", "|\r\n") + "|");
        try
        {
            var conversor = new EventoTxtConverter();
            var esperado = conversor.Converter(arquivoPadrao, Contexto).Xml;
            var atual = conversor.Converter(arquivoLegado, Contexto).Xml;
            Assert.Equal(esperado, atual);
        }
        finally
        {
            File.Delete(arquivoPadrao);
            File.Delete(arquivoLegado);
        }
    }

    [Theory]
    [InlineData("tpAutor|1", "tpAutor|2", "tpAutor")]
    [InlineData("gPgto.CNPJBasePSP|00000000", "gPgto.CNPJBasePSP|", "CNPJBasePSP")]
    [InlineData("gPgto.idTransacao|ABC", "gPgto.idTransacao|ABC\r\ngPgto.idTransacao|DEF", "exatamente um")]
    public void Evento110300CriticaDadosObrigatoriosInvalidos(string original, string substituicao, string mensagem)
    {
        var conteudo = "evento|1\r\nCNPJ|00000000000191\r\nchNFe|41261000000000000191550010000000011000000010\r\n" +
            "tpEvento|110300\r\ncOrgaoAutor|41\r\ntpAutor|1\r\nverAplic|TESTE\r\nnProt|141260000000001\r\n" +
            "gPgto.idTransacao|ABC\r\ngPgto.tpMeioPgto|01\r\ngPgto.CNPJReceb|00000000000191\r\n" +
            "gPgto.CNPJBasePSP|00000000\r\n";
        var arquivo = Criar(conteudo.Replace(original, substituicao));
        try
        {
            var erro = Assert.Throws<FormatException>(() => new EventoTxtConverter().Converter(arquivo, Contexto));
            Assert.Contains(mensagem, erro.Message);
        }
        finally { File.Delete(arquivo); }
    }

    [Fact]
    public void DistribuicaoDeEventoPreservaNomeTextualDoTipoLegado()
    {
        const string chave = "41260812345678000195550010000000011000000010";
        const string evento = "<procEventoNFe><evento><infEvento><chNFe>" + chave + "</chNFe><tpEvento>110110</tpEvento><nSeqEvento>2</nSeqEvento></infEvento></evento></procEventoNFe>";
        var zip = Unimake.Business.DFe.Utility.Compress.GZIPCompress(evento);
        var retorno = "<retDistDFeInt><tpAmb>2</tpAmb><verAplic>T</verAplic><cStat>138</cStat><xMotivo>OK</xMotivo><dhResp>D</dhResp><ultNSU>1</ultNSU><maxNSU>1</maxNSU><loteDistDFeInt><docZip NSU=\"1\" schema=\"procEventoNFe_v1.00.xsd\">" + zip + "</docZip></loteDistDFeInt></retDistDFeInt>";

        Assert.Contains("procEventoNFe;1;" + chave + ";tpEvCCe;02", new DistribuicaoDFeTxtConverter().ConverterRetorno(retorno));
    }

    private static string Criar(string conteudo)
    {
        var arquivo = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N") + ".txt");
        File.WriteAllText(arquivo, conteudo);
        return arquivo;
    }
}
