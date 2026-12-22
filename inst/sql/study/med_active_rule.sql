upper(trim(m.medication_order_mode)) = 'OUTPATIENT'
    and m.medication_order_start_date < u.t0
    and (least(m.medication_order_end_date, m.medication_order_discontinued_date) >= u.t0
      or (m.medication_order_end_date is null and m.medication_order_discontinued_date is null
        and m.medication_order_start_date >= u.t0 - {{lookback}}))
