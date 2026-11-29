package sqlrows

import (
	"context"
	"database/sql"
	"errors"
	"testing"
	"time"

	_ "modernc.org/sqlite"
)

func openDB(t *testing.T) *sql.DB {
	t.Helper()
	db, err := sql.Open("sqlite", ":memory:")
	if err != nil {
		t.Fatal(err)
	}
	db.SetMaxOpenConns(1)
	t.Cleanup(func() { db.Close() })
	if _, err := db.Exec(`CREATE TABLE t (n INTEGER); INSERT INTO t VALUES (1), (2)`); err != nil {
		t.Fatal(err)
	}
	return db
}

func scanInt(row interface{ Scan(...any) error }) (int, error) {
	var n int
	err := row.Scan(&n)
	return n, err
}

func TestListRowsAnswersEveryRow(t *testing.T) {
	// Act
	got, err := ListRows(context.Background(), openDB(t), `SELECT n FROM t ORDER BY n`, scanInt)

	// Assert
	if err != nil || len(got) != 2 || got[0] != 1 || got[1] != 2 {
		t.Fatalf("ListRows = %v, %v", got, err)
	}
}

func TestListRowsFailsWholeOnOneRowThatDoesNotDecode(t *testing.T) {
	// Arrange
	boom := errors.New("bad row")
	scan := func(row interface{ Scan(...any) error }) (int, error) {
		n, err := scanInt(row)
		if n == 2 {
			return 0, boom
		}
		return n, err
	}

	// Act
	got, err := ListRows(context.Background(), openDB(t), `SELECT n FROM t ORDER BY n`, scan)

	// Assert
	if !errors.Is(err, boom) || got != nil {
		t.Fatalf("ListRows = %v, %v; want the row's failure and nothing", got, err)
	}
}

func TestListRowsAnswersAQueryThatFails(t *testing.T) {
	if _, err := ListRows(context.Background(), openDB(t), `SELECT n FROM absent`, scanInt); err == nil {
		t.Fatal("ListRows read a table that is not there")
	}
}

func TestTouchedRowAnswersWhetherAWriteFoundARow(t *testing.T) {
	// Arrange
	db := openDB(t)
	hit, err1 := db.Exec(`UPDATE t SET n = 3 WHERE n = 1`)
	miss, err2 := db.Exec(`UPDATE t SET n = 3 WHERE n = 9`)
	if err1 != nil || err2 != nil {
		t.Fatal(err1, err2)
	}

	// Act
	touched, errA := TouchedRow(hit)
	untouched, errB := TouchedRow(miss)

	// Assert
	if errA != nil || errB != nil || !touched || untouched {
		t.Fatalf("TouchedRow = %v (%v), %v (%v)", touched, errA, untouched, errB)
	}
}

func TestNanosRoundTripsAnInstantInUTC(t *testing.T) {
	// Arrange
	at := time.Date(2026, 11, 29, 12, 0, 0, 5, time.FixedZone("x", 3600))

	// Act
	got := FromNanos(Nanos(at))

	// Assert
	if !got.Equal(at) || got.Location() != time.UTC {
		t.Fatalf("FromNanos(Nanos(%v)) = %v, want the same instant in UTC", at, got)
	}
}
