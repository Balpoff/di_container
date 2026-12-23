package demo;

/**
 * Реализация {@link PaymentGateway} с конструктором без аргументов.
 */
public class StripeGateway implements PaymentGateway {
    public StripeGateway() {
    }

    @Override
    public String charge(int amountCents) {
        return "stripe-charged:" + amountCents;
    }
}