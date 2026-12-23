package demo;

/**
 * Вторая реализация {@link PaymentGateway}.
 * Используется для демонстрации ошибки неоднозначности и выбора по квалификатору (:id).
 */
public class FakeGateway implements PaymentGateway {
    public FakeGateway() {
    }

    @Override
    public String charge(int amountCents) {
        return "fake-charged:" + amountCents;
    }
}