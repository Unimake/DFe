using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Net;
using System.Net.Http;
using System.Runtime.InteropServices;
using System.Text;
using Newtonsoft.Json.Linq;
using Unimake.Business.DFe.ConsumirServico.Contracts;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using DISPPARAMS = System.Runtime.InteropServices.ComTypes.DISPPARAMS;
using EXCEPINFO = System.Runtime.InteropServices.ComTypes.EXCEPINFO;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;

namespace Unimake.DFe.Test.AACBS.BugFixes.Interop32
{
    internal static class AACBSNewtonsoftInterop32Test
    {
        private const string Cnpj = "00000001";
        private const string Webhook = "https://example.com/retorno?a=1&b=2";
        private const string Parcial = "PAGAMENTO_PARCIAL";
        private const string Tiquete = "TIQUETE-SINTETICO";
        private const string InicioJson = "{\"urlRetorno\":\"" + Webhook + "\"";
        private const int TamanhoVariantX86 = 16;

        [UnmanagedFunctionPointer(CallingConvention.StdCall, CharSet = CharSet.Unicode)]
        private delegate int GetIDsOfNames(IntPtr instancia, ref Guid iid,
            [MarshalAs(UnmanagedType.LPArray, ArraySubType = UnmanagedType.LPWStr)] string[] nomes,
            uint quantidade, uint lcid, out int dispId);

        [UnmanagedFunctionPointer(CallingConvention.StdCall)]
        private delegate int Invoke(IntPtr instancia, int dispId, ref Guid iid, uint lcid, ushort flags,
            ref DISPPARAMS parametros, IntPtr resultado, out EXCEPINFO erro, out uint argumentoComErro);

        [DllImport("oleaut32.dll")]
        private static extern int VariantClear(IntPtr variante);

        [STAThread]
        private static int Main()
        {
            try
            {
                ConferirAmbiente();
                var chave = new string('1', 44);
                ConferirOperacao(new ServicosAACBS.ConsultarCreditos(),
                    new XmlAACBS.ConsultarCreditos { Cnpj = Cnpj, UrlRetorno = Webhook },
                    "creditos", InicioJson + "}");
                ConferirOperacao(new ServicosAACBS.ConsultarPagamentos(),
                    new XmlAACBS.ConsultarPagamentos { Cnpj = Cnpj, UrlRetorno = Webhook },
                    "pagamentos", InicioJson + "}");
                ConferirOperacao(new ServicosAACBS.ConsultarRecolhimentos(),
                    new XmlAACBS.ConsultarRecolhimentos { Cnpj = Cnpj, UrlRetorno = Webhook },
                    "recolhimentos", InicioJson + "}");
                ConferirOperacao(new ServicosAACBS.GerarDarfAdquirente(), new XmlAACBS.GerarDarfAdquirente
                {
                    Cnpj = Cnpj,
                    UrlRetorno = Webhook,
                    ChaveDFE = new List<string> { chave },
                    OpcaoPagamento = Parcial,
                    ValorDarfParcial = new List<decimal> { 123.45m }
                }, "rad", InicioJson + ",\"chaveDFE\":[\"" + chave + "\"],\"opcaoPagamento\":\"" +
                    Parcial + "\",\"valorDarfParcial\":[123.45]}");
                ConferirOperacao(new ServicosAACBS.GerarDarfContribuinte(), new XmlAACBS.GerarDarfContribuinte
                {
                    Cnpj = Cnpj,
                    UrlRetorno = Webhook,
                    Pa = "02/2028",
                    OpcaoPagamento = Parcial,
                    ValorDarfParcial = 123.45m
                }, "pcont", InicioJson + ",\"pa\":\"02/2028\",\"opcaoPagamento\":\"" +
                    Parcial + "\",\"valorDarfParcial\":123.45}");
                return 0;
            }
            catch (Exception erro)
            {
                Console.Error.WriteLine(erro);
                return 1;
            }
        }

        private static void ConferirAmbiente()
        {
            var biblioteca = typeof(JToken).Assembly;
            var versao = FileVersionInfo.GetVersionInfo(biblioteca.Location).FileVersion;
            var arquivoEsperado = Path.Combine(AppDomain.CurrentDomain.BaseDirectory, "Newtonsoft.Json.dll");
            Console.WriteLine("Processo de {0} bits. Newtonsoft.Json {1}. GAC={2}. Arquivo: {3}",
                IntPtr.Size * 8, versao, biblioteca.GlobalAssemblyCache, biblioteca.Location);

            if (IntPtr.Size != 4 || biblioteca.GlobalAssemblyCache || versao != "13.0.1.25517" ||
                !string.Equals(biblioteca.Location, arquivoEsperado, StringComparison.OrdinalIgnoreCase))
            {
                throw new InvalidOperationException(
                    "O teste requer um processo de 32 bits com a Newtonsoft.Json 13.0.1 carregada da pasta de execução.");
            }
        }

        private static void ConferirOperacao(ServicosAACBS.ServicoBase servico, object envio,
            string rota, string jsonEsperado)
        {
            var nome = servico.GetType().Name;
            var transporte = new TransporteSimulado();
            var configuracao = new Configuracao
            {
                TipoAmbiente = TipoAmbiente.Producao,
                ClientID = Guid.NewGuid().ToString("N"),
                ClientSecret = "SINTETICO",
                HasProxy = false
            };

            using (servico)
            using (ApiTransportExecutorFactory.Override(() => transporte))
            {
                try
                {
                    ExecutarViaCom(servico, envio, configuracao);
                    if (transporte.Quantidade != 2 || transporte.MetodoFiscal != "POST" ||
                        !transporte.UriFiscal.EndsWith("/" + rota + "/" + Cnpj, StringComparison.Ordinal) ||
                        transporte.CorpoFiscal != jsonEsperado)
                    {
                        throw new InvalidOperationException(
                            "Requisição inesperada. Corpo esperado: " + jsonEsperado +
                            ". Corpo recebido: " + transporte.CorpoFiscal);
                    }

                    var retorno = servico.RetornoWSXML.DocumentElement;
                    var tiquete = retorno["tiqueteSolicitacao", retorno.NamespaceURI];
                    if (servico.HttpStatusCode != HttpStatusCode.Created || retorno.LocalName != "ret" + nome ||
                        tiquete == null || tiquete.InnerText != Tiquete)
                    {
                        throw new InvalidOperationException("A operação deve devolver o XML com o tíquete simulado.");
                    }
                }
                catch (Exception erro)
                {
                    throw new InvalidOperationException("Falha via COM em " + nome + ".", erro);
                }
            }

            Console.WriteLine("PASS IDispatch::Invoke " + nome);
        }

        private static void ExecutarViaCom(object servico, object envio, Configuracao configuracao)
        {
            var dispatch = Marshal.GetIDispatchForObject(servico);
            var argumentos = Marshal.AllocCoTaskMem(2 * TamanhoVariantX86);
            try
            {
                for (var offset = 0; offset < 2 * TamanhoVariantX86; offset += sizeof(int))
                {
                    Marshal.WriteInt32(argumentos, offset, 0);
                }

                var vtable = Marshal.ReadIntPtr(dispatch);
                var getIDs = (GetIDsOfNames)Marshal.GetDelegateForFunctionPointer(
                    Marshal.ReadIntPtr(vtable, 5 * IntPtr.Size), typeof(GetIDsOfNames));
                var invoke = (Invoke)Marshal.GetDelegateForFunctionPointer(
                    Marshal.ReadIntPtr(vtable, 6 * IntPtr.Size), typeof(Invoke));
                var iid = Guid.Empty;
                int dispId;
                Marshal.ThrowExceptionForHR(getIDs(dispatch, ref iid, new[] { "Executar" }, 1, 0, out dispId));

                // IDispatch recebe os argumentos em ordem inversa em rgvarg.
                Marshal.GetNativeVariantForObject(configuracao, argumentos);
                Marshal.GetNativeVariantForObject(envio, IntPtr.Add(argumentos, TamanhoVariantX86));
                var parametros = new DISPPARAMS { rgvarg = argumentos, cArgs = 2 };
                EXCEPINFO erro;
                uint argumentoComErro;
                const ushort DispatchMethod = 1;
                var hr = invoke(dispatch, dispId, ref iid, 0, DispatchMethod, ref parametros,
                    IntPtr.Zero, out erro, out argumentoComErro);
                if (hr < 0)
                {
                    throw new COMException(string.Format(
                        "IDispatch::Invoke falhou (HRESULT 0x{0:X8}, scode 0x{1:X8}). {2}",
                        hr, erro.scode, erro.bstrDescription), hr);
                }
            }
            finally
            {
                VariantClear(argumentos);
                VariantClear(IntPtr.Add(argumentos, TamanhoVariantX86));
                Marshal.FreeCoTaskMem(argumentos);
                Marshal.Release(dispatch);
            }
        }

        private sealed class TransporteSimulado : IApiTransportExecutor
        {
            internal int Quantidade { get; private set; }
            internal string MetodoFiscal { get; private set; }
            internal string UriFiscal { get; private set; }
            internal string CorpoFiscal { get; private set; }

            public TransportResponse Execute(TransportRequest requisicao)
            {
                Quantidade++;
                if (Quantidade == 1)
                {
                    return Responder(HttpStatusCode.OK,
                        "{\"access_token\":\"TOKEN-SINTETICO\",\"token_type\":\"Bearer\",\"expires_in\":3600}");
                }

                if (Quantidade != 2)
                {
                    throw new InvalidOperationException("Requisição extra no transporte simulado.");
                }

                MetodoFiscal = requisicao.Method;
                UriFiscal = requisicao.RequestUri;
                CorpoFiscal = requisicao.HttpContent.ReadAsStringAsync().GetAwaiter().GetResult();
                return Responder(HttpStatusCode.Created,
                    "{\"tiqueteSolicitacao\":\"" + Tiquete + "\",\"tEASegundos\":-1}");
            }

            private static TransportResponse Responder(HttpStatusCode status, string corpo)
            {
                return new TransportResponse
                {
                    StatusCode = status,
                    HttpResponseMessage = new HttpResponseMessage(status)
                    {
                        Content = new StringContent(corpo, Encoding.UTF8, "application/json")
                    }
                };
            }
        }
    }
}
