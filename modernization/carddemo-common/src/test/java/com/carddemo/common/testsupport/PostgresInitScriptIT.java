package com.carddemo.common.testsupport;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.List;
import org.junit.jupiter.api.Test;

/** ADR-0004 rule 1 on the real init script: one schema per service, each reachable only by its own role. */
class PostgresInitScriptIT {

    private static Connection connect(String service) throws SQLException {
        return DriverManager.getConnection(CarddemoPostgres.container().getJdbcUrl(),
                CarddemoPostgres.username(service), CarddemoPostgres.password(service));
    }

    @Test
    void createsOneSchemaPerServiceOwnedByItsRole() throws SQLException {
        var c = CarddemoPostgres.container();
        try (Connection admin = DriverManager.getConnection(c.getJdbcUrl(), c.getUsername(), c.getPassword());
             ResultSet rs = admin.createStatement().executeQuery(
                     "select nspname, pg_get_userbyid(nspowner) from pg_namespace where nspname in "
                             + "('auth','account','card','transaction','batch') order by nspname")) {
            List<String> owners = new ArrayList<>();
            while (rs.next()) {
                owners.add(rs.getString(1) + "=" + rs.getString(2));
            }
            assertThat(owners).containsExactly("account=carddemo_account", "auth=carddemo_auth",
                    "batch=carddemo_batch", "card=carddemo_card", "transaction=carddemo_transaction");
        }
    }

    @Test
    void roleWritesItsOwnSchemaOnly() throws SQLException {
        try (Connection auth = connect("auth")) {
            auth.createStatement().execute("create table probe_own (id int)");
            auth.createStatement().execute("drop table auth.probe_own");
            assertThatThrownBy(() -> auth.createStatement().execute("create table account.probe (id int)"))
                    .hasMessageContaining("permission denied for schema account");
            assertThatThrownBy(() -> auth.createStatement().execute("create table public.probe (id int)"))
                    .hasMessageContaining("permission denied for schema public");
        }
    }

    @Test
    void roleCannotConnectToMaintenanceDatabases() {
        var c = CarddemoPostgres.container();
        for (String db : new String[] {"postgres", "template1"}) {
            String url = c.getJdbcUrl().replace("/" + CarddemoPostgres.DATABASE, "/" + db);
            assertThatThrownBy(() -> DriverManager.getConnection(url, CarddemoPostgres.username("auth"),
                    CarddemoPostgres.password("auth")).close())
                    .hasMessageContaining("permission denied for database \"" + db + "\"");
        }
    }

    @Test
    void roleCannotReadAnotherServicesTables() throws SQLException {
        try (Connection account = connect("account")) {
            account.createStatement().execute("create table if not exists account.ledger_probe (id int)");
        }
        try (Connection card = connect("card")) {
            assertThatThrownBy(() -> card.createStatement().executeQuery("select * from account.ledger_probe"))
                    .hasMessageContaining("permission denied for schema account");
        }
    }
}
