using System;
using System.Collections.Generic;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Unimake.Exceptions;

namespace Unimake.Business.DFe.Xml.Validar
{
    /// <summary>
    /// Localiza no catálogo a regra aplicável ao XML que será validado.
    /// </summary>
    internal static class ResolvedorServicoValidacao
    {
        internal static XmlNode Resolver(XmlDocument xml, string versao, TipoDFe tipoDFe, string tagRaiz, XmlDocument catalogo,
            PadraoNFSe padraoNFSe, Servico? operacao = null)
        {
            if (tipoDFe == TipoDFe.NFSe)
            {
                return ResolverNFSe(xml, versao, tagRaiz, catalogo, padraoNFSe, operacao);
            }

            if (tipoDFe == TipoDFe.ESocial || tipoDFe == TipoDFe.EFDReinf)
            {
                return ResolverPorTagIdentificadora(xml, tipoDFe, catalogo);
            }

            return ResolverDFe(xml, versao, tipoDFe, tagRaiz, catalogo);
        }

        internal static XmlNode ResolverPorTagIdentificadora(XmlDocument xml, TipoDFe tipoDFe, XmlDocument catalogo)
        {
            foreach (var servico in ObterServicosDFe(catalogo, tipoDFe))
            {
                var identificador = servico.Attributes?["tagIdentificadora"]?.Value;

                if (!string.IsNullOrWhiteSpace(identificador) && ContemElemento(xml, identificador))
                {
                    return servico;
                }
            }

            return null;
        }

        internal static XmlNode ResolverNFSe(XmlDocument xml, string versao, string tagRaiz, XmlDocument catalogo,
            PadraoNFSe padraoNFSe, Servico? operacao = null)
        {
            var servico = ResolverNFSePorPadrao(xml, versao, tagRaiz, catalogo, padraoNFSe.ToString(), operacao);

            if (servico == null && padraoNFSe == PadraoNFSe.SIGCORP)
            {
                servico = ResolverNFSePorPadrao(xml, versao, tagRaiz, catalogo, PadraoNFSe.NACIONAL.ToString(), operacao);
            }

            return servico;
        }

        private static XmlNode ResolverNFSePorPadrao(XmlDocument xml, string versao, string tagRaiz, XmlDocument catalogo,
            string nomePadrao, Servico? operacao)
        {

            var padrao = catalogo
                .SelectNodes("/ServicosValidacao/NFSe/Padrao")
                .Cast<XmlNode>()
                .FirstOrDefault(x => string.Equals(x.Attributes?["nome"]?.Value, nomePadrao, StringComparison.Ordinal));

            if (padrao == null)
            {
                return null;
            }

            var candidatos = padrao
                .SelectNodes("Servico")
                .Cast<XmlNode>()
                .Where(x => TagRaizCorresponde(x, xml, tagRaiz))
                .Where(x => string.IsNullOrWhiteSpace(versao) || string.Equals(x.Attributes?["versao"]?.Value, versao, StringComparison.Ordinal))
                .ToList();

            var raiz = xml.DocumentElement;
            if (nomePadrao == nameof(PadraoNFSe.NACIONAL) && versao == "1.02" &&
                (raiz?.LocalName == "DPS" || raiz?.LocalName == "NFSe"))
            {
                return ResolverEmissaoOuConsultaNacional102(raiz, candidatos, operacao);
            }

            if (candidatos.Count == 1)
            {
                return candidatos[0];
            }

            XmlNode generico = null;

            foreach (var servico in candidatos)
            {
                var identificador = servico.Attributes?["tagIdentificadora"]?.Value?.Split(':').Last();

                if (string.IsNullOrWhiteSpace(identificador))
                {
                    if (generico == null)
                    {
                        generico = servico;
                    }

                    continue;
                }

                if (string.Equals(xml.DocumentElement?.LocalName, identificador, StringComparison.Ordinal) ||
                    ContemElemento(xml, identificador))
                {
                    return servico;
                }
            }

            return generico;
        }

        private static XmlNode ResolverEmissaoOuConsultaNacional102(XmlElement raiz, IEnumerable<XmlNode> candidatos, Servico? operacao)
        {
            var dps = raiz.LocalName == "DPS";
            var nomeGrupo = dps ? "infDPS" : "infNFSe";
            var campoEmissao = dps ? "tpAmb" : "nNFSe";
            var grupo = raiz[nomeGrupo, NfseNs.Ns];
            var consultaExplicita = operacao == (dps ? Servico.NFSeConsultarNfsePorRps : Servico.NFSeConsultarNfse);
            if (consultaExplicita)
            {
                if (string.IsNullOrWhiteSpace(grupo?.GetAttribute("Id")))
                {
                    throw new InvalidOperationException($"A consulta da NFS-e Nacional 1.02 exige o atributo Id em {nomeGrupo}.");
                }

                return candidatos.FirstOrDefault(servico => servico.Attributes["tagIdentificadora"]?.Value == nomeGrupo);
            }

            if (grupo?[campoEmissao, NfseNs.Ns] != null)
            {
                return candidatos.FirstOrDefault(servico => servico.Attributes["tagIdentificadora"]?.Value == campoEmissao);
            }

            if (grupo != null && !string.IsNullOrWhiteSpace(grupo.GetAttribute("Id")) &&
                !grupo.ChildNodes.OfType<XmlElement>().Any())
            {
                return candidatos.FirstOrDefault(servico => servico.Attributes["tagIdentificadora"]?.Value == nomeGrupo);
            }

            throw new InvalidOperationException(
                $"O XML da NFS-e Nacional 1.02 exige a tag {campoEmissao} em {nomeGrupo} para emissão ou somente o atributo Id para consulta.");
        }

        internal static XmlNode ResolverDFe(string versao, TipoDFe tipoDFe, string tagRaiz, XmlDocument catalogo)
        {
            return ResolverDFe(null, versao, tipoDFe, tagRaiz, catalogo);
        }

        internal static XmlNode ResolverDFe(XmlDocument xml, string versao, TipoDFe tipoDFe, string tagRaiz, XmlDocument catalogo)
        {
            var servicos = ObterServicosDFe(catalogo, tipoDFe);

            if (tipoDFe == TipoDFe.CIOT)
            {
                servicos = FiltrarServicosCIOTPorProvedor(servicos, ObterProvedorCIOT(xml));
            }

            var servico = Procurar(servicos, tagRaiz, versao);

            if (servico == null && !string.IsNullOrWhiteSpace(versao))
            {
                servico = Procurar(servicos, tagRaiz, string.Empty);
            }

            if (servico == null && string.IsNullOrWhiteSpace(versao))
            {
                var candidatos = servicos
                    .Where(x => string.Equals(x.Attributes?["tagRaiz"]?.Value, tagRaiz, StringComparison.Ordinal))
                    .ToList();

                if (candidatos.Count == 1)
                {
                    servico = candidatos[0];
                }
            }

            if (servico == null && tipoDFe == TipoDFe.CTe && tagRaiz == "consStatServCte")
            {
                servico = Procurar(servicos, "consStatServCTe", versao);
            }

            return servico;
        }

        private static List<XmlNode> FiltrarServicosCIOTPorProvedor(IEnumerable<XmlNode> servicos, ProvedorCIOT provedor)
        {
            return servicos
                .Where(x =>
                {
                    var provedorConfigurado = x.Attributes?["provedorCIOT"]?.Value;

                    if (provedor == ProvedorCIOT.EFrete)
                    {
                        return string.Equals(provedorConfigurado, nameof(ProvedorCIOT.EFrete), StringComparison.Ordinal);
                    }

                    return string.IsNullOrWhiteSpace(provedorConfigurado) ||
                        string.Equals(provedorConfigurado, nameof(ProvedorCIOT.ANTT), StringComparison.Ordinal);
                })
                .ToList();
        }

        private static ProvedorCIOT ObterProvedorCIOT(XmlDocument xml)
        {
            var tagProvedor = xml?.DocumentElement?
                .ChildNodes
                .Cast<XmlNode>()
                .FirstOrDefault(x => x.NodeType == XmlNodeType.Element && x.LocalName == "ProvedorCIOT");

            if (tagProvedor == null || string.IsNullOrWhiteSpace(tagProvedor.InnerText))
            {
                return ProvedorCIOT.ANTT;
            }

            ProvedorCIOT provedor;
            if (!Enum.TryParse(tagProvedor.InnerText.Trim(), false, out provedor) || !Enum.IsDefined(typeof(ProvedorCIOT), provedor))
            {
                throw new ValidarXMLException("A tag ProvedorCIOT deve conter ANTT ou EFrete.");
            }

            return provedor;
        }

        private static List<XmlNode> ObterServicosDFe(XmlDocument catalogo, TipoDFe tipoDFe)
        {
            var raiz = catalogo.DocumentElement?
                .ChildNodes
                .Cast<XmlNode>()
                .FirstOrDefault(x => x.NodeType == XmlNodeType.Element && x.Name == tipoDFe.ToString());

            return raiz?
                .ChildNodes
                .Cast<XmlNode>()
                .Where(x => x.NodeType == XmlNodeType.Element && x.Name == "Servico")
                .ToList() ?? new List<XmlNode>();
        }

        private static XmlNode Procurar(IEnumerable<XmlNode> servicos, string tagRaiz, string versao)
        {
            return servicos.FirstOrDefault(x =>
                string.Equals(x.Attributes?["tagRaiz"]?.Value, tagRaiz, StringComparison.Ordinal) &&
                string.Equals(x.Attributes?["versao"]?.Value ?? string.Empty, versao ?? string.Empty, StringComparison.Ordinal));
        }

        private static bool TagRaizCorresponde(XmlNode servico, XmlDocument xml, string tagRaiz)
        {
            var tagRaizConfigurada = servico.Attributes?["tagRaiz"]?.Value;

            if (string.IsNullOrWhiteSpace(tagRaizConfigurada))
            {
                return false;
            }

            if (string.Equals(tagRaizConfigurada, tagRaiz, StringComparison.Ordinal))
            {
                return true;
            }

            return string.Equals(ObterNomeLocal(tagRaizConfigurada), xml.DocumentElement?.LocalName, StringComparison.Ordinal);
        }

        private static string ObterNomeLocal(string nome)
        {
            return nome?.Split(':').Last();
        }

        private static bool ContemElemento(XmlDocument xml, string localName)
        {
            return xml
                .SelectNodes("//*")
                .Cast<XmlNode>()
                .Any(x => string.Equals(x.LocalName, localName, StringComparison.Ordinal));
        }
    }
}
