module Widgets.Freira.Prompts exposing (Prompt, all)

{-| What the voice recorder asks to be read aloud (React freira/voice/voice-samples.ts):
phonetically varied pt-BR, plus English. Generated from the original list.
-}


type alias Prompt =
    { id : String, lang : String, text : String }


all : List Prompt
all =
    [ { id = "pt-001", lang = "pt", text = "Bom dia! A bateria está em setenta e sete por cento." }
    , { id = "pt-002", lang = "pt", text = "Carregando oitocentos e vinte watts agora." }
    , { id = "pt-003", lang = "pt", text = "Posso destrancar o carro?" }
    , { id = "pt-004", lang = "pt", text = "O carro está trancado e com a bateria em oitenta e dois por cento." }
    , { id = "pt-005", lang = "pt", text = "A temperatura do inversor é de quarenta e um graus." }
    , { id = "pt-006", lang = "pt", text = "A geladeira está consumindo cento e quarenta watts." }
    , { id = "pt-007", lang = "pt", text = "Os painéis solares estão gerando dois quilowatts e meio." }
    , { id = "pt-008", lang = "pt", text = "Hoje o sol rendeu dezoito quilowatts-hora." }
    , { id = "pt-009", lang = "pt", text = "A previsão é de chuva amanhã à tarde." }
    , { id = "pt-010", lang = "pt", text = "Liguei o ar-condicionado da sala em vinte e três graus." }
    , { id = "pt-011", lang = "pt", text = "Desliguei a bomba da piscina." }
    , { id = "pt-012", lang = "pt", text = "Quer que eu acenda a luz da varanda?" }
    , { id = "pt-013", lang = "pt", text = "A câmera da garagem detectou movimento às duas e quinze." }
    , { id = "pt-014", lang = "pt", text = "Hoje as galinhas botaram doze ovos." }
    , { id = "pt-015", lang = "pt", text = "A tensão da bateria está em cinquenta e um vírgula dois volts." }
    , { id = "pt-016", lang = "pt", text = "A corrente de carga é de trinta e cinco amperes." }
    , { id = "pt-017", lang = "pt", text = "A rede elétrica caiu há dez minutos." }
    , { id = "pt-018", lang = "pt", text = "O gerador não está ligado." }
    , { id = "pt-019", lang = "pt", text = "O consumo da casa está alto: três mil e duzentos watts." }
    , { id = "pt-020", lang = "pt", text = "A caixa d'água está com setenta por cento." }
    , { id = "pt-021", lang = "pt", text = "A qualidade da água do tanque está boa." }
    , { id = "pt-022", lang = "pt", text = "O pH da água está em sete vírgula quatro." }
    , { id = "pt-023", lang = "pt", text = "A impressora terminou a peça." }
    , { id = "pt-024", lang = "pt", text = "Faltam quarenta minutos para a impressão terminar." }
    , { id = "pt-025", lang = "pt", text = "O carregador do carro está desligado." }
    , { id = "pt-026", lang = "pt", text = "Vou avisar no Telegram quando a bateria encher." }
    , { id = "pt-027", lang = "pt", text = "Certo, regra criada." }
    , { id = "pt-028", lang = "pt", text = "Não encontrei esse dispositivo." }
    , { id = "pt-029", lang = "pt", text = "Desculpe, não entendi. Pode repetir?" }
    , { id = "pt-030", lang = "pt", text = "Feito!" }
    , { id = "pt-031", lang = "pt", text = "Pronto, está desligado." }
    , { id = "pt-032", lang = "pt", text = "Tudo certo por aqui." }
    , { id = "pt-033", lang = "pt", text = "A energia solar cobre toda a casa neste momento." }
    , { id = "pt-034", lang = "pt", text = "Estamos usando a bateria desde as seis da tarde." }
    , { id = "pt-035", lang = "pt", text = "A bateria aguenta até amanhã de manhã." }
    , { id = "pt-036", lang = "pt", text = "Sugiro desligar o aquecedor para economizar." }
    , { id = "pt-037", lang = "pt", text = "A tomada do freezer está ligada." }
    , { id = "pt-038", lang = "pt", text = "O ventilador do quarto está no nível dois." }
    , { id = "pt-039", lang = "pt", text = "A porta da frente está aberta." }
    , { id = "pt-040", lang = "pt", text = "O portão foi fechado às sete e meia." }
    , { id = "pt-041", lang = "pt", text = "Às vezes a internet oscila quando chove." }
    , { id = "pt-042", lang = "pt", text = "Quantos graus está fazendo lá fora?" }
    , { id = "pt-043", lang = "pt", text = "Lá fora estão vinte e oito graus e o céu está limpo." }
    , { id = "pt-044", lang = "pt", text = "A umidade do ar está em sessenta e cinco por cento." }
    , { id = "pt-045", lang = "pt", text = "O vento está a quinze quilômetros por hora." }
    , { id = "pt-046", lang = "pt", text = "O inversor um está gerando mais que o inversor dois." }
    , { id = "pt-047", lang = "pt", text = "O controlador de carga está em modo flutuação." }
    , { id = "pt-048", lang = "pt", text = "Atenção: a bateria está abaixo de vinte por cento." }
    , { id = "pt-049", lang = "pt", text = "Cuidado, o inversor está esquentando." }
    , { id = "pt-050", lang = "pt", text = "Quer que eu reduza a carga?" }
    , { id = "pt-051", lang = "pt", text = "Um, dois, três, quatro, cinco, seis, sete, oito, nove, dez." }
    , { id = "pt-052", lang = "pt", text = "Onze, doze, treze, catorze, quinze, dezesseis, dezessete, dezoito, dezenove, vinte." }
    , { id = "pt-053", lang = "pt", text = "Trinta, quarenta, cinquenta, sessenta, setenta, oitenta, noventa, cem." }
    , { id = "pt-054", lang = "pt", text = "Duzentos, trezentos, quatrocentos, quinhentos, seiscentos." }
    , { id = "pt-055", lang = "pt", text = "Setecentos, oitocentos, novecentos, mil, dois mil." }
    , { id = "pt-056", lang = "pt", text = "Zero vírgula cinco, um e meio, dois e um quarto." }
    , { id = "pt-057", lang = "pt", text = "Primeiro, segundo, terceiro, quarto, quinto." }
    , { id = "pt-058", lang = "pt", text = "Segunda, terça, quarta, quinta, sexta, sábado e domingo." }
    , { id = "pt-059", lang = "pt", text = "Janeiro, fevereiro, março, abril, maio e junho." }
    , { id = "pt-060", lang = "pt", text = "Julho, agosto, setembro, outubro, novembro e dezembro." }
    , { id = "pt-061", lang = "pt", text = "Hoje é sete de novembro de dois mil e vinte e seis." }
    , { id = "pt-062", lang = "pt", text = "São nove horas e trinta e cinco minutos." }
    , { id = "pt-063", lang = "pt", text = "O alarme está marcado para as cinco e quarenta." }
    , { id = "pt-064", lang = "pt", text = "Watts, quilowatts, volts, amperes e graus Celsius." }
    , { id = "pt-065", lang = "pt", text = "Megawatt-hora, miliampere e quilômetro." }
    , { id = "pt-066", lang = "pt", text = "A filha do vizinho trabalha na olaria." }
    , { id = "pt-067", lang = "pt", text = "O ninho da andorinha caiu do telhado." }
    , { id = "pt-068", lang = "pt", text = "O carro do Roberto ficou parado na rua." }
    , { id = "pt-069", lang = "pt", text = "A rosa vermelha murchou com o calor." }
    , { id = "pt-070", lang = "pt", text = "O cachorro late quando o caminhão passa." }
    , { id = "pt-071", lang = "pt", text = "A chave do galpão está na gaveta da cozinha." }
    , { id = "pt-072", lang = "pt", text = "José viajou de jipe até a fazenda." }
    , { id = "pt-073", lang = "pt", text = "O exame foi exatamente às seis horas." }
    , { id = "pt-074", lang = "pt", text = "A máquina de lavar terminou o ciclo." }
    , { id = "pt-075", lang = "pt", text = "O pão de queijo ficou crocante por fora." }
    , { id = "pt-076", lang = "pt", text = "As mãos do pedreiro estão sujas de cimento." }
    , { id = "pt-077", lang = "pt", text = "Os limões caíram do limoeiro no quintal." }
    , { id = "pt-078", lang = "pt", text = "Os pães e as maçãs estão na cesta." }
    , { id = "pt-079", lang = "pt", text = "Um bom café coado faz toda a diferença." }
    , { id = "pt-080", lang = "pt", text = "Ninguém sabe onde ficou o controle remoto." }
    , { id = "pt-081", lang = "pt", text = "Sempre que chove, o gramado fica verde." }
    , { id = "pt-082", lang = "pt", text = "O bombeiro consertou o encanamento ontem." }
    , { id = "pt-083", lang = "pt", text = "A tempestade derrubou um galho no quintal." }
    , { id = "pt-084", lang = "pt", text = "O hipopótamo é um animal enorme e pesado." }
    , { id = "pt-085", lang = "pt", text = "A girafa estica o pescoço para comer as folhas." }
    , { id = "pt-086", lang = "pt", text = "O professor explicou a lição com paciência." }
    , { id = "pt-087", lang = "pt", text = "A criança pulou de alegria quando viu o presente." }
    , { id = "pt-088", lang = "pt", text = "O jornal de hoje trouxe boas notícias." }
    , { id = "pt-089", lang = "pt", text = "O vovô gosta de contar histórias antigas." }
    , { id = "pt-090", lang = "pt", text = "A abelha voou de flor em flor." }
    , { id = "pt-091", lang = "pt", text = "O sapo coaxa na beira do lago." }
    , { id = "pt-092", lang = "pt", text = "A fumaça subiu pela chaminé." }
    , { id = "pt-093", lang = "pt", text = "O relógio da parede atrasou cinco minutos." }
    , { id = "pt-094", lang = "pt", text = "O trem chegou à estação com dez minutos de atraso." }
    , { id = "pt-095", lang = "pt", text = "O piloto anunciou que vamos pousar em breve." }
    , { id = "pt-096", lang = "pt", text = "O peixe nadou rápido para debaixo da pedra." }
    , { id = "pt-097", lang = "pt", text = "Trouxe uvas, peras e laranjas da feira." }
    , { id = "pt-098", lang = "pt", text = "A loja abre às oito e fecha às dezoito horas." }
    , { id = "pt-099", lang = "pt", text = "Ele comprou um chapéu de palha para o verão." }
    , { id = "pt-100", lang = "pt", text = "A lâmpada queimou e precisamos trocar." }
    , { id = "pt-101", lang = "pt", text = "O fio desencapado pode causar um curto-circuito." }
    , { id = "pt-102", lang = "pt", text = "O disjuntor desarmou de novo." }
    , { id = "pt-103", lang = "pt", text = "O painel solar precisa de limpeza." }
    , { id = "pt-104", lang = "pt", text = "A poeira reduz a geração em quase dez por cento." }
    , { id = "pt-105", lang = "pt", text = "A chuva lavou os painéis e a geração melhorou." }
    , { id = "pt-106", lang = "pt", text = "O céu nublado diminuiu a produção de energia." }
    , { id = "pt-107", lang = "pt", text = "De noite a casa usa só a bateria." }
    , { id = "pt-108", lang = "pt", text = "De madrugada o consumo cai bastante." }
    , { id = "pt-109", lang = "pt", text = "O freezer liga e desliga sozinho." }
    , { id = "pt-110", lang = "pt", text = "A bomba de calor está aquecendo a água." }
    , { id = "pt-111", lang = "pt", text = "O chuveiro elétrico consome muita energia." }
    , { id = "pt-112", lang = "pt", text = "Melhor esperar o sol para lavar roupa." }
    , { id = "pt-113", lang = "pt", text = "Agora é um bom momento para carregar o carro." }
    , { id = "pt-114", lang = "pt", text = "O carro está com autonomia de trezentos e dez quilômetros." }
    , { id = "pt-115", lang = "pt", text = "As janelas do carro estão fechadas." }
    , { id = "pt-116", lang = "pt", text = "O ar-condicionado do quarto está desligado." }
    , { id = "pt-117", lang = "pt", text = "A luz da cozinha ficou acesa a noite toda." }
    , { id = "pt-118", lang = "pt", text = "Quer que eu desligue tudo antes de dormir?" }
    , { id = "pt-119", lang = "pt", text = "Boa noite! Durma bem." }
    , { id = "pt-120", lang = "pt", text = "Boa tarde! Como posso ajudar?" }
    , { id = "pt-121", lang = "pt", text = "Oi, eu sou o Freira." }
    , { id = "pt-122", lang = "pt", text = "Pode falar, estou ouvindo." }
    , { id = "pt-123", lang = "pt", text = "Um momento, estou verificando." }
    , { id = "pt-124", lang = "pt", text = "Deixa eu ver os dados de hoje." }
    , { id = "pt-125", lang = "pt", text = "Já volto com a resposta." }
    , { id = "pt-126", lang = "pt", text = "Isso eu não consigo fazer ainda." }
    , { id = "pt-127", lang = "pt", text = "Você tem certeza?" }
    , { id = "pt-128", lang = "pt", text = "Confirmo: desligar o aquecedor da piscina?" }
    , { id = "pt-129", lang = "pt", text = "Cancelei a ação." }
    , { id = "pt-130", lang = "pt", text = "Tudo bem, não vou mexer em nada." }
    , { id = "pt-131", lang = "pt", text = "A senha está errada, tente de novo." }
    , { id = "pt-132", lang = "pt", text = "Encontrei três dispositivos novos na rede." }
    , { id = "pt-133", lang = "pt", text = "O sensor de temperatura parou de responder." }
    , { id = "pt-134", lang = "pt", text = "O dispositivo está offline há duas horas." }
    , { id = "pt-135", lang = "pt", text = "Reiniciei o roteador." }
    , { id = "pt-136", lang = "pt", text = "A conexão voltou ao normal." }
    , { id = "pt-137", lang = "pt", text = "Nenhum alerta nas últimas vinte e quatro horas." }
    , { id = "pt-138", lang = "pt", text = "Houve dois alertas hoje de manhã." }
    , { id = "pt-139", lang = "pt", text = "O último evento foi às três e dez da tarde." }
    , { id = "pt-140", lang = "pt", text = "A média de consumo desta semana foi menor." }
    , { id = "pt-141", lang = "pt", text = "Este mês geramos mais energia que no mês passado." }
    , { id = "pt-142", lang = "pt", text = "Economizamos cerca de duzentos reais na conta de luz." }
    , { id = "pt-143", lang = "pt", text = "O excesso de energia foi para a bateria." }
    , { id = "pt-144", lang = "pt", text = "A bateria encheu às onze e meia." }
    , { id = "pt-145", lang = "pt", text = "A bateria descarregou até trinta por cento." }
    , { id = "pt-146", lang = "pt", text = "O estado de carga caiu rápido por causa do forno." }
    , { id = "pt-147", lang = "pt", text = "O forno elétrico está ligado há quarenta minutos." }
    , { id = "pt-148", lang = "pt", text = "O micro-ondas consome mil e duzentos watts." }
    , { id = "pt-149", lang = "pt", text = "A televisão está em modo de espera." }
    , { id = "pt-150", lang = "pt", text = "O computador do escritório está ligado." }
    , { id = "pt-151", lang = "pt", text = "O quarto das crianças está a vinte e dois graus." }
    , { id = "pt-152", lang = "pt", text = "Abra a janela para ventilar a casa." }
    , { id = "pt-153", lang = "pt", text = "Feche as cortinas para manter o frescor." }
    , { id = "pt-154", lang = "pt", text = "Hoje vai fazer calor, até trinta e quatro graus." }
    , { id = "pt-155", lang = "pt", text = "Amanhã esfria e pode chover à noite." }
    , { id = "pt-156", lang = "pt", text = "A lua cheia ilumina o quintal." }
    , { id = "pt-157", lang = "pt", text = "Os pássaros cantam bem cedo na mata." }
    , { id = "pt-158", lang = "pt", text = "O galo cantou às cinco da manhã." }
    , { id = "pt-159", lang = "pt", text = "A horta precisa de água hoje." }
    , { id = "pt-160", lang = "pt", text = "O irrigador ficou ligado por quinze minutos." }
    , { id = "pt-161", lang = "pt", text = "As tilápias estão comendo bem." }
    , { id = "pt-162", lang = "pt", text = "A ração dos peixes está acabando." }
    , { id = "pt-163", lang = "pt", text = "O nível do tanque baixou dois centímetros." }
    , { id = "pt-164", lang = "pt", text = "O oxigênio da água está adequado." }
    , { id = "pt-165", lang = "pt", text = "A cerca elétrica está funcionando." }
    , { id = "pt-166", lang = "pt", text = "O portão da garagem travou na metade." }
    , { id = "pt-167", lang = "pt", text = "Um caminhão de entrega parou na frente de casa." }
    , { id = "pt-168", lang = "pt", text = "Chegou uma encomenda para você." }
    , { id = "pt-169", lang = "pt", text = "A campainha tocou duas vezes." }
    , { id = "pt-170", lang = "pt", text = "Tem alguém no portão." }
    , { id = "pt-171", lang = "pt", text = "A câmera do quintal está sem imagem." }
    , { id = "pt-172", lang = "pt", text = "Gravei um vídeo do movimento." }
    , { id = "pt-173", lang = "pt", text = "Mandei a foto no Telegram." }
    , { id = "pt-174", lang = "pt", text = "Foi um gato, não uma pessoa." }
    , { id = "pt-175", lang = "pt", text = "O cachorro está dormindo na varanda." }
    , { id = "pt-176", lang = "pt", text = "Que ótimo! Fico feliz em ajudar." }
    , { id = "pt-177", lang = "pt", text = "Puxa, que pena." }
    , { id = "pt-178", lang = "pt", text = "Nossa, a conta veio alta este mês!" }
    , { id = "pt-179", lang = "pt", text = "Ah, entendi agora." }
    , { id = "pt-180", lang = "pt", text = "Hum, deixa eu pensar." }
    , { id = "pt-181", lang = "pt", text = "Claro, pode deixar comigo." }
    , { id = "pt-182", lang = "pt", text = "Sim." }
    , { id = "pt-183", lang = "pt", text = "Não." }
    , { id = "pt-184", lang = "pt", text = "Talvez mais tarde." }
    , { id = "pt-185", lang = "pt", text = "Obrigado!" }
    , { id = "pt-186", lang = "pt", text = "De nada." }
    , { id = "pt-187", lang = "pt", text = "Até logo!" }
    , { id = "pt-188", lang = "pt", text = "O rato roeu a roupa do rei de Roma." }
    , { id = "pt-189", lang = "pt", text = "Três pratos de trigo para três tigres tristes." }
    , { id = "pt-190", lang = "pt", text = "O peito do pé de Pedro é preto." }
    , { id = "pt-191", lang = "pt", text = "A aranha arranha a jarra, a jarra arranha a aranha." }
    , { id = "pt-192", lang = "pt", text = "Sabia que o sabiá sabia assobiar?" }
    , { id = "pt-193", lang = "pt", text = "Em junho, o frio chega com força ao sul." }
    , { id = "pt-194", lang = "pt", text = "Ela guardou as joias numa caixinha de madeira." }
    , { id = "pt-195", lang = "pt", text = "O xadrez exige concentração e paciência." }
    , { id = "pt-196", lang = "pt", text = "Ganhei um quebra-cabeça de mil peças." }
    , { id = "pt-197", lang = "pt", text = "O açúcar acabou, precisamos comprar mais." }
    , { id = "pt-198", lang = "pt", text = "O síndico marcou a reunião para quinta-feira." }
    , { id = "pt-199", lang = "pt", text = "A ponte velha foi reformada no ano passado." }
    , { id = "pt-200", lang = "pt", text = "Os bombons derreteram no calor." }
    , { id = "pt-201", lang = "pt", text = "A palhoça ficou pronta antes da festa junina." }
    , { id = "pt-202", lang = "pt", text = "A mulher olhou pela janela e sorriu." }
    , { id = "pt-203", lang = "pt", text = "O homem ajustou o relógio e saiu apressado." }
    , { id = "pt-204", lang = "pt", text = "Quem chegou primeiro ganhou o prêmio." }
    , { id = "pt-205", lang = "pt", text = "Quanto custa a nova bateria de lítio?" }
    , { id = "pt-206", lang = "pt", text = "Uma bateria de lítio dura cerca de dez anos." }
    , { id = "pt-207", lang = "pt", text = "Cada módulo tem cem amperes-hora." }
    , { id = "pt-208", lang = "pt", text = "São quatro módulos em paralelo." }
    , { id = "pt-209", lang = "pt", text = "O banco de baterias tem dezenove quilowatts-hora." }
    , { id = "pt-210", lang = "pt", text = "A EcoFlow está carregando pela tomada." }
    , { id = "pt-211", lang = "pt", text = "O Felicity está em modo bateria." }
    , { id = "pt-212", lang = "pt", text = "O SRNE informa geração de oitocentos watts." }
    , { id = "pt-213", lang = "pt", text = "O Tuya respondeu em menos de um segundo." }
    , { id = "pt-214", lang = "pt", text = "O BYD está estacionado na garagem." }
    , { id = "pt-215", lang = "pt", text = "O Song Plus está com a porta destravada." }
    , { id = "en-001", lang = "en", text = "Good morning! The battery is at seventy-seven percent." }
    , { id = "en-002", lang = "en", text = "Charging at eight hundred twenty watts right now." }
    , { id = "en-003", lang = "en", text = "Should I unlock the car?" }
    , { id = "en-004", lang = "en", text = "The car is locked and charged to eighty-two percent." }
    , { id = "en-005", lang = "en", text = "The inverter temperature is forty-one degrees." }
    , { id = "en-006", lang = "en", text = "The fridge is drawing one hundred forty watts." }
    , { id = "en-007", lang = "en", text = "The solar panels are producing two and a half kilowatts." }
    , { id = "en-008", lang = "en", text = "Today the panels produced eighteen kilowatt-hours." }
    , { id = "en-009", lang = "en", text = "Rain is expected tomorrow afternoon." }
    , { id = "en-010", lang = "en", text = "I turned the living room air conditioner on at twenty-three degrees." }
    , { id = "en-011", lang = "en", text = "I switched off the pool pump." }
    , { id = "en-012", lang = "en", text = "Do you want me to turn on the porch light?" }
    , { id = "en-013", lang = "en", text = "The garage camera saw motion at two fifteen." }
    , { id = "en-014", lang = "en", text = "The hens laid twelve eggs today." }
    , { id = "en-015", lang = "en", text = "The battery voltage is fifty-one point two volts." }
    , { id = "en-016", lang = "en", text = "The grid went down ten minutes ago." }
    , { id = "en-017", lang = "en", text = "The house is using three thousand two hundred watts." }
    , { id = "en-018", lang = "en", text = "The water tank is seventy percent full." }
    , { id = "en-019", lang = "en", text = "The printer finished the part." }
    , { id = "en-020", lang = "en", text = "Forty minutes left on the print." }
    , { id = "en-021", lang = "en", text = "I'll let you know on Telegram when the battery is full." }
    , { id = "en-022", lang = "en", text = "Done! The rule is saved." }
    , { id = "en-023", lang = "en", text = "I couldn't find that device." }
    , { id = "en-024", lang = "en", text = "Sorry, I didn't catch that. Could you say it again?" }
    , { id = "en-025", lang = "en", text = "All good here." }
    , { id = "en-026", lang = "en", text = "We have been running on the battery since six p.m." }
    , { id = "en-027", lang = "en", text = "The battery will last until tomorrow morning." }
    , { id = "en-028", lang = "en", text = "The front door is open." }
    , { id = "en-029", lang = "en", text = "How hot is it outside?" }
    , { id = "en-030", lang = "en", text = "It's twenty-eight degrees and the sky is clear." }
    , { id = "en-031", lang = "en", text = "One, two, three, four, five, six, seven, eight, nine, ten." }
    , { id = "en-032", lang = "en", text = "Eleven, twelve, thirteen, fourteen, fifteen, sixteen, seventeen, eighteen, nineteen, twenty." }
    , { id = "en-033", lang = "en", text = "Thirty, forty, fifty, sixty, seventy, eighty, ninety, one hundred." }
    , { id = "en-034", lang = "en", text = "Monday, Tuesday, Wednesday, Thursday, Friday, Saturday and Sunday." }
    , { id = "en-035", lang = "en", text = "It's nine thirty-five in the morning." }
    , { id = "en-036", lang = "en", text = "Watts, kilowatts, volts, amps and degrees Celsius." }
    , { id = "en-037", lang = "en", text = "The quick brown fox jumps over the lazy dog." }
    , { id = "en-038", lang = "en", text = "She sells seashells by the seashore." }
    , { id = "en-039", lang = "en", text = "A thick cloud of smoke rose from the chimney." }
    , { id = "en-040", lang = "en", text = "The judge asked the witness a strange question." }
    , { id = "en-041", lang = "en", text = "Please measure the voltage before touching the wires." }
    , { id = "en-042", lang = "en", text = "Whose shoes are these by the garage door?" }
    , { id = "en-043", lang = "en", text = "The weather was warm, so we went for a walk." }
    , { id = "en-044", lang = "en", text = "Hi, I'm Freira. How can I help?" }
    , { id = "en-045", lang = "en", text = "Just a moment, I'm checking." }
    , { id = "en-046", lang = "en", text = "Are you sure?" }
    , { id = "en-047", lang = "en", text = "I cancelled it." }
    , { id = "en-048", lang = "en", text = "Thank you!" }
    , { id = "en-049", lang = "en", text = "See you later!" }
    , { id = "en-050", lang = "en", text = "Good night, sleep well." }
    ]
