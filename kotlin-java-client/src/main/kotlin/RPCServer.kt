import com.rabbitmq.client.AMQP
import com.rabbitmq.client.ConnectionFactory
import com.rabbitmq.client.DefaultConsumer
import com.rabbitmq.client.Envelope

class RPCServer {
    companion object {
        const val RPC_QUEUE_NAME = "rpc_queue"

        fun fib(n: Int): Int {
            var a = 0
            var b = 1
            repeat(n) {
                val next = a + b
                a = b
                b = next
            }
            return a
        }
    }
}

fun main(args: Array<String>) {
    val factory = ConnectionFactory()
    factory.host = "localhost"
    val connection = factory.newConnection()
    val channel = connection.createChannel()

    channel.queueDeclare(RPCServer.RPC_QUEUE_NAME, true, false, false, mapOf("x-queue-type" to "quorum"))

    channel.basicQos(1)

    System.out.println(" [x] Awaiting RPC requests")

    val consumer = object : DefaultConsumer(channel) {
        override fun handleDelivery(consumerTag: String, envelope: Envelope, properties: AMQP.BasicProperties, body: ByteArray) {
            val replyProps = AMQP.BasicProperties.Builder()
                    .correlationId(properties.correlationId)
                    .build()
            val message = String(body, charset("UTF-8"))
            val n = Integer.parseInt(message)
            println(" [.] fib($message)")
            val response = RPCServer.fib(n).toString()
            channel.basicPublish("", properties.replyTo, replyProps, response.toByteArray())
            channel.basicAck(envelope.deliveryTag, false)
        }
    }

    channel.basicConsume(RPCServer.RPC_QUEUE_NAME, false, consumer)
    // Wait and be prepared to consume the message from RPC client.
    while (true) {
        synchronized(consumer) {
            (consumer as Object).wait()
        }
    }
}