package com.aws.carddemo.service;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Customer;
import com.aws.carddemo.dto.AccountDetails;
import com.aws.carddemo.dto.AccountUpdateRequest;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.CustomerRepository;
import com.aws.carddemo.util.CobolDates;
import com.aws.carddemo.util.CobolText;
import java.math.BigDecimal;
import java.time.Clock;
import java.time.LocalDate;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** COACTVWC (account view) and COACTUPC (account update). */
@Service
public class AccountService {

    /** CSLKPCDY VALID-US-STATE-CODE. */
    static final Set<String> US_STATE_CODES = Set.of("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "FL", "GA",
            "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE",
            "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT",
            "VT", "VA", "WA", "WV", "WI", "WY", "DC", "AS", "GU", "MP", "PR", "VI");
    private static final Pattern ALPHA = Pattern.compile("[A-Za-z ]+");
    private static final Pattern PHONE = Pattern.compile("\\(?(\\d{3})\\)?-?(\\d{3})-?(\\d{4})");
    private static final Pattern SSN = Pattern.compile("(\\d{3})-?(\\d{2})-?(\\d{4})");
    private static final BigDecimal MAX_AMOUNT = new BigDecimal("9999999999.99");

    private final AccountRepository accounts;
    private final CustomerRepository customers;
    private final CardXrefRepository xrefs;
    private final Clock clock;

    public AccountService(AccountRepository accounts, CustomerRepository customers, CardXrefRepository xrefs,
                          Clock clock) {
        this.accounts = accounts;
        this.customers = customers;
        this.xrefs = xrefs;
        this.clock = clock;
    }

    @Transactional(readOnly = true)
    public AccountDetails view(String accountId) {
        Long id = parseAccountId(accountId);
        Account account = readAccount(id);
        Customer customer = readCustomer(id);
        return AccountDetails.of(account, customer, null);
    }

    @Transactional
    public AccountDetails update(String accountId, AccountUpdateRequest req) {
        Long id = parseAccountId(accountId);
        Account account = readAccount(id);
        Customer customer = readCustomer(id);
        validate(req);

        boolean changed = applyAccount(account, req) | applyCustomer(customer, req);
        if (!changed) {
            throw CardDemoException.invalid("No change detected with respect to values fetched.");
        }
        accounts.save(account);
        customers.save(customer);
        return AccountDetails.of(account, customer, "Changes committed to database");
    }

    /** 1210-EDIT-ACCOUNT: 11 digit, non-zero. */
    public static Long parseAccountId(String accountId) {
        String v = accountId == null ? "" : accountId.trim();
        if (CobolText.isBlank(v)) {
            throw CardDemoException.invalid("Account number not provided");
        }
        if (!CobolText.isNumeric(v) || v.length() > 11 || Long.parseLong(v) == 0) {
            throw CardDemoException.invalid("Account number must be a non zero 11 digit number");
        }
        return Long.parseLong(v);
    }

    private Account readAccount(Long id) {
        return accounts.findById(id).orElseThrow(() ->
                CardDemoException.notFound("Account:" + CobolText.zeroPad(id, 11) + " not found in Acct Master file"));
    }

    /** 9200-GETCARDXREF-BYACCT + 9400-GETCUSTDATA-BYCUST. */
    private Customer readCustomer(Long accountId) {
        CardXref xref = xrefs.findFirstByAccount(accountId).orElseThrow(() ->
                CardDemoException.notFound("Account:" + CobolText.zeroPad(accountId, 11)
                        + " not found in Cross ref file"));
        return customers.findById(xref.getCustomerId()).orElseThrow(() ->
                CardDemoException.notFound("CustId:" + CobolText.zeroPad(xref.getCustomerId(), 9)
                        + " not found in customer master"));
    }

    /** 1200-EDIT-MAP-INPUTS. */
    void validate(AccountUpdateRequest r) {
        yesNo(r.activeStatus(), "Account Status");
        amount(r.creditLimit(), "Credit Limit");
        amount(r.cashCreditLimit(), "Cash Credit Limit");
        amount(r.currentBalance(), "Current Balance");
        amount(r.currentCycleCredit(), "Current Cycle Credit Limit");
        amount(r.currentCycleDebit(), "Current Cycle Debit Limit");
        date(r.openDate(), "Open Date", false);
        date(r.expirationDate(), "Expiry Date", false);
        date(r.reissueDate(), "Reissue Date", false);
        ssn(r.ssn());
        date(r.dateOfBirth(), "Date of Birth", true);
        if (r.ficoCreditScore() == null) {
            throw CardDemoException.invalid("FICO Score must be supplied.");
        }
        if (r.ficoCreditScore() < 300 || r.ficoCreditScore() > 850) {
            throw CardDemoException.invalid("FICO Score: should be between 300 and 850");
        }
        alpha(r.firstName(), "First Name", true);
        alpha(r.middleName(), "Middle Name", false);
        alpha(r.lastName(), "Last Name", true);
        required(r.addressLine1(), "Address Line 1");
        required(r.stateCode(), "State");
        if (!US_STATE_CODES.contains(CobolText.upper(r.stateCode().trim()))) {
            throw CardDemoException.invalid("State: is not a valid state code");
        }
        required(r.zip(), "Zip");
        // 1245-EDIT-NUM-REQD with length 5: only the first 5 bytes of the X(10) ZIP must be numeric (ZIP+4 is kept).
        String zip = r.zip().trim();
        if (zip.length() < 5 || zip.length() > 10 || !CobolText.isNumeric(zip.substring(0, 5))) {
            throw CardDemoException.invalid("Zip must be a 5 digit number.");
        }
        if (!UsStateZipCodes.isValidCombo(r.stateCode(), zip)) {
            throw CardDemoException.invalid("Invalid zip code for state");
        }
        alpha(r.city(), "City", true);
        alpha(r.countryCode(), "Country", true);
        phone(r.phoneNumber1(), "Phone Number 1");
        phone(r.phoneNumber2(), "Phone Number 2");
        required(r.eftAccountId(), "EFT Account Id");
        if (!CobolText.isNumeric(r.eftAccountId().trim())) {
            throw CardDemoException.invalid("EFT Account Id must be all numeric.");
        }
        yesNo(r.primaryCardHolderIndicator(), "Primary Card Holder");
    }

    private static void required(String v, String field) {
        if (CobolText.isBlank(v)) {
            throw CardDemoException.invalid(field + " must be supplied.");
        }
    }

    private static void yesNo(String v, String field) {
        required(v, field);
        if (!"Y".equals(v) && !"N".equals(v)) {
            throw CardDemoException.invalid(field + " must be Y or N.");
        }
    }

    private static void alpha(String v, String field, boolean mandatory) {
        if (CobolText.isBlank(v)) {
            if (mandatory) {
                throw CardDemoException.invalid(field + " must be supplied.");
            }
            return;
        }
        if (!ALPHA.matcher(v).matches()) {
            throw CardDemoException.invalid(field + " can have alphabets only.");
        }
    }

    private static void amount(BigDecimal v, String field) {
        if (v == null) {
            throw CardDemoException.invalid(field + " must be supplied.");
        }
        if (v.scale() > 2 || v.abs().compareTo(MAX_AMOUNT) > 0) {
            throw CardDemoException.invalid(field + " is not valid");
        }
    }

    private void date(String v, String field, boolean notInFuture) {
        required(v, field);
        LocalDate d = CobolDates.parse(v);
        if (d == null) {
            throw CardDemoException.invalid(field + " must be a valid date in YYYY-MM-DD format");
        }
        if (notInFuture && d.isAfter(LocalDate.now(clock))) {
            throw CardDemoException.invalid(field + ": cannot be in the future");
        }
    }

    private static void ssn(String v) {
        required(v, "SSN");
        Matcher m = SSN.matcher(v.trim());
        if (!m.matches()) {
            throw CardDemoException.invalid("SSN must be a 9 digit number in the format 999-99-9999");
        }
        int part1 = Integer.parseInt(m.group(1));
        if (part1 == 0 || part1 == 666 || part1 >= 900) {
            throw CardDemoException.invalid("SSN: First 3 chars: should not be 000, 666, or between 900 and 999");
        }
    }

    private static void phone(String v, String field) {
        if (CobolText.isBlank(v)) {
            return;
        }
        Matcher m = PHONE.matcher(v.trim());
        if (!m.matches()) {
            throw CardDemoException.invalid(field + ": must be in the format (999)999-9999");
        }
        if (m.group(1).startsWith("0") || m.group(1).startsWith("1")) {
            throw CardDemoException.invalid(field + ": Not valid North America general purpose area code");
        }
    }

    private static boolean applyAccount(Account a, AccountUpdateRequest r) {
        boolean changed = false;
        changed |= set(a.getActiveStatus(), r.activeStatus(), a::setActiveStatus);
        changed |= setAmount(a.getCurrentBalance(), r.currentBalance(), a::setCurrentBalance);
        changed |= setAmount(a.getCreditLimit(), r.creditLimit(), a::setCreditLimit);
        changed |= setAmount(a.getCashCreditLimit(), r.cashCreditLimit(), a::setCashCreditLimit);
        changed |= set(a.getOpenDate(), r.openDate(), a::setOpenDate);
        changed |= set(a.getExpirationDate(), r.expirationDate(), a::setExpirationDate);
        changed |= set(a.getReissueDate(), r.reissueDate(), a::setReissueDate);
        changed |= setAmount(a.getCurrentCycleCredit(), r.currentCycleCredit(), a::setCurrentCycleCredit);
        changed |= setAmount(a.getCurrentCycleDebit(), r.currentCycleDebit(), a::setCurrentCycleDebit);
        if (r.groupId() != null) {
            changed |= set(a.getGroupId(), r.groupId(), a::setGroupId);
        }
        return changed;
    }

    private static boolean applyCustomer(Customer c, AccountUpdateRequest r) {
        boolean changed = false;
        changed |= set(c.getFirstName(), r.firstName(), c::setFirstName);
        changed |= set(c.getMiddleName(), CobolText.isBlank(r.middleName()) ? "" : r.middleName(), c::setMiddleName);
        changed |= set(c.getLastName(), r.lastName(), c::setLastName);
        changed |= set(c.getAddressLine1(), r.addressLine1(), c::setAddressLine1);
        changed |= set(c.getAddressLine2(), r.addressLine2() == null ? "" : r.addressLine2(), c::setAddressLine2);
        changed |= set(c.getAddressLine3(), r.city(), c::setAddressLine3);
        changed |= set(c.getStateCode(), CobolText.upper(r.stateCode().trim()), c::setStateCode);
        changed |= set(c.getCountryCode(), r.countryCode(), c::setCountryCode);
        changed |= set(c.getZip(), r.zip().trim(), c::setZip);
        changed |= set(c.getPhoneNumber1(), normalizePhone(r.phoneNumber1()), c::setPhoneNumber1);
        changed |= set(c.getPhoneNumber2(), normalizePhone(r.phoneNumber2()), c::setPhoneNumber2);
        Matcher m = SSN.matcher(r.ssn().trim());
        m.matches();
        Long ssn = Long.parseLong(m.group(1) + m.group(2) + m.group(3));
        if (!ssn.equals(c.getSsn())) {
            c.setSsn(ssn);
            changed = true;
        }
        changed |= set(c.getGovernmentIssuedId(), r.governmentIssuedId() == null ? "" : r.governmentIssuedId(),
                c::setGovernmentIssuedId);
        changed |= set(c.getDateOfBirth(), r.dateOfBirth(), c::setDateOfBirth);
        changed |= set(c.getEftAccountId(), r.eftAccountId().trim(), c::setEftAccountId);
        changed |= set(c.getPrimaryCardHolderIndicator(), r.primaryCardHolderIndicator(),
                c::setPrimaryCardHolderIndicator);
        if (!r.ficoCreditScore().equals(c.getFicoCreditScore())) {
            c.setFicoCreditScore(r.ficoCreditScore());
            changed = true;
        }
        return changed;
    }

    /** Stored as (999)999-9999 like the sample CUSTDATA records. */
    private static String normalizePhone(String v) {
        if (CobolText.isBlank(v)) {
            return "";
        }
        Matcher m = PHONE.matcher(v.trim());
        m.matches();
        return "(" + m.group(1) + ")" + m.group(2) + "-" + m.group(3);
    }

    private static boolean set(String current, String value, java.util.function.Consumer<String> setter) {
        String cur = current == null ? "" : CobolText.rtrim(current);
        String val = value == null ? "" : CobolText.rtrim(value);
        if (Objects.equals(cur, val)) {
            return false;
        }
        setter.accept(val);
        return true;
    }

    private static boolean setAmount(BigDecimal current, BigDecimal value,
                                     java.util.function.Consumer<BigDecimal> setter) {
        if (current != null && current.compareTo(value) == 0) {
            return false;
        }
        setter.accept(value.setScale(2));
        return true;
    }
}
