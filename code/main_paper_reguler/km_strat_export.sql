-- Data survival kontak serumah + KOVARIAT untuk KM berstrata (reguler household)
CREATE TEMP TABLE _tb AS
  SELECT pid, min(dt) fd, max(a15) a15 FROM (
    SELECT ("PSTV01"::bigint)::text pid, "FKL03"::date dt,
      (upper("FKL15A") ~ '^A15' OR upper("FKL16") ~ '^A15' OR upper("FKL17A") ~ '^A15' OR upper("FKL18") ~ '^A15' OR upper("SDX") ~ '(^|[^A-Z])A15')::int a15
    FROM reguler.fkrtl
      WHERE upper("FKL15A") ~ '^A1[5-9]' OR upper("FKL16") ~ '^A1[5-9]' OR upper("FKL17A") ~ '^A1[5-9]' OR upper("FKL18") ~ '^A1[5-9]' OR upper("SDX") ~ '(^|[^A-Z])A1[5-9]'
    UNION ALL SELECT ("PSTV01"::bigint)::text, date_kap::date, (upper("FKP15") ~ '^A15')::int FROM reguler.fktp_2015_2016 WHERE upper("FKP15") ~ '^A1[5-9]'
    UNION ALL SELECT ("PSTV01"::bigint)::text, date_kap::date, (upper("FKP15") ~ '^A15')::int FROM reguler.fktp_2017_2018 WHERE upper("FKP15") ~ '^A1[5-9]'
    UNION ALL SELECT ("PSTV01"::bigint)::text, date_kap::date, (upper("FKP15") ~ '^A15')::int FROM reguler.fktp_2019_2020 WHERE upper("FKP15") ~ '^A1[5-9]'
    UNION ALL SELECT ("PSTV01"::bigint)::text, date_kap::date, (upper("FKP15") ~ '^A15')::int FROM reguler.fktp_2021 WHERE upper("FKP15") ~ '^A1[5-9]'
    UNION ALL SELECT ("PSTV01"::bigint)::text, date_kap::date, (upper("FKP15") ~ '^A15')::int FROM reguler.fktp_2022 WHERE upper("FKP15") ~ '^A1[5-9]'
    UNION ALL SELECT ("PSTV01"::bigint)::text, date_kap::date, (upper("FKP15") ~ '^A15')::int FROM reguler.fktp_2023 WHERE upper("FKP15") ~ '^A1[5-9]'
    UNION ALL SELECT ("PSTV01"::bigint)::text, date_kap::date, (upper("FKP15") ~ '^A15')::int FROM reguler.fktp_2024 WHERE upper("FKP15") ~ '^A1[5-9]'
  ) z WHERE dt IS NOT NULL GROUP BY pid;

CREATE TEMP TABLE _person AS
  SELECT m.pid, m.hh, m.w, t.fd, m.sex, m.byear, m.seg, m.prov
  FROM (SELECT DISTINCT ON (("PSTV01"::bigint)::text) ("PSTV01"::bigint)::text pid, ("PSTV02"::bigint)::text hh,
           "PSTV15" w, "PSTV05"::int sex, EXTRACT(YEAR FROM "PSTV03"::date)::int byear, "PSTV08"::int seg, "PSTV09"::int prov
        FROM reguler.member ORDER BY ("PSTV01"::bigint)::text, member_year DESC NULLS LAST) m
  LEFT JOIN _tb t USING (pid);
CREATE INDEX ON _person(hh);

-- kasus indeks per RT = orang dgn fd paling awal; ambil status A15-nya (sumber paling menular)
CREATE TEMP TABLE _idx AS
  SELECT DISTINCT ON (hh) hh, fd first_tb, COALESCE((SELECT a15 FROM _tb WHERE _tb.pid=_person.pid),0) idx_a15
  FROM _person WHERE fd IS NOT NULL ORDER BY hh, fd;

\copy (SELECT i.hh, p.w, (CASE WHEN p.fd IS NOT NULL AND p.fd > i.first_tb THEN (p.fd - i.first_tb) ELSE (DATE '2024-12-31' - i.first_tb) END) AS time_days, (CASE WHEN p.fd IS NOT NULL AND p.fd > i.first_tb THEN 1 ELSE 0 END) AS event, EXTRACT(YEAR FROM i.first_tb)::int idx_year, p.sex, (EXTRACT(YEAR FROM i.first_tb)::int - p.byear) AS age_t0, p.seg, p.prov, i.idx_a15 FROM _person p JOIN _idx i USING (hh) WHERE (p.fd IS NULL OR p.fd > i.first_tb)) TO 'km_contacts_strat.csv' CSV HEADER;
