package demo;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Реализация {@link AuditLogger}, хранящая записи в памяти.
 * Демонстрирует:
 * <ul>
 *   <li>внедрение другой Java-зависимости через конструктор по интерфейсу {@link PaymentGateway};</li>
 *   <li>вызов хуков инициализации ({@link #init()}) и деинициализации ({@link #shutdown()}).</li>
 * </ul>
 */
public class MemoryAuditLogger implements AuditLogger {
    private final PaymentGateway gateway;
    private final List<String> entries = new ArrayList<>();
    private boolean initialized = false;
    private boolean destroyed = false;

    public MemoryAuditLogger(PaymentGateway gateway) {
        this.gateway = gateway;
    }

    /** Хук инициализации (аналог @PostConstruct). */
    public void init() {
        this.initialized = true;
    }

    /** Хук деинициализации (аналог @PreDestroy). */
    public void shutdown() {
        this.destroyed = true;
    }

    public boolean isInitialized() {
        return initialized;
    }

    public boolean isDestroyed() {
        return destroyed;
    }

    public PaymentGateway getGateway() {
        return gateway;
    }

    @Override
    public void log(String message) {
        entries.add(message);
    }

    @Override
    public List<String> getEntries() {
        return Collections.unmodifiableList(entries);
    }
}