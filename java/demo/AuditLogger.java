package demo;

import java.util.List;

/**
 * Java-интерфейс журнала аудита операций.
 */
public interface AuditLogger {
    /**
     * Добавляет запись в журнал.
     *
     * @param message текст записи
     */
    void log(String message);

    /**
     * Возвращает неизменяемый список накопленных записей.
     *
     * @return список записей журнала
     */
    List<String> getEntries();
}