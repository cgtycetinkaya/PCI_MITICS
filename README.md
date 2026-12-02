	library(CASdatasets)
	data(norfire, package = "CASdatasets")
	x <- norfire$Loss2012
	x <- x / median(x)
	
	th_ml <- fit_ml(x)   # ML parameter estimates 
	th_lm <- fit_lm(x)   # L-moment parameter estimates 
	
	# VaR, TVaR, and LEV at selected levels
	alpha <- c(0.90, 0.95, 0.99, 0.995)
	d_grid <- c(0.5, 1, 5)
	qBurr(alpha, th_ml["lambda"], th_ml["beta"])
	tvarBurr(alpha, th_ml["lambda"], th_ml["beta"])
	levBurr(d_grid, th_ml["lambda"], th_ml["beta"]) 
  
  plot_diagnostics(x, th_ml, th_lm, which = 1)     # QQ plot 
	plot_diagnostics(x, th_ml, th_lm, which = 2)     # Survival function
	plot_diagnostics(x, th_ml, th_lm, which = 3:5)   # TVaR, LEV, VaR curves 

  	set.seed(2024)
	bt_ml <- boot_run(x, method = "ML", type = "par", 
	th0 = th_ml, B = 1000, p = 0.99)
	bt_lm <- boot_run(x, method = "LM", type = "par", 
	th0 = th_lm, B = 1000, p = 0.99)
	
	pt <- rbind(
	ML      = c(VaR = qBurr(0.99, th_ml["lambda"], th_ml["beta"]),
	TVaR = tvarBurr(0.99, th_ml["lambda"], th_ml["beta"])),
	Lmoment = c(VaR = qBurr(0.99, th_lm["lambda"], th_lm["beta"]),
	TVaR = tvarBurr(0.99, th_lm["lambda"], th_lm["beta"]))
	)
	
	ci_table(bt_ml, pt["ML", ])       # 95% intervals (ML)
	ci_table(bt_lm, pt["Lmoment", ])  # 95% intervals (L-moments)
	plot_boot(list(ML = bt_ml, LM = bt_lm), "Parametric Bootstrap")

  res <- run_burr_analysis(x, p = 0.99, B = 1000, normalize = FALSE, seed = 2024, plot = TRUE)
