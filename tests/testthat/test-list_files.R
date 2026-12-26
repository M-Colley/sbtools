test_that("recursive file list includes more than 20 children", {
	new_item <- function(id, files = list()) {
		structure(list(id = id, hasChildren = id == "parent", files = files), 
							class = "sbitem")
	}
	kids <- lapply(1:25, function(i) {
		new_item(paste0("kid", i), 
						 list(list(name = paste0(i, ".csv"), size = 1L, url = "u")))
	})
	local_mocked_bindings(
		session_val = function() NULL,
		session_validate = function(...) TRUE,
		item_get = function(...) new_item("parent"),
		# stands in for the request, which returns at most `limit` children
		query_sb = function(query_list, ..., limit = 20) {
			if (query_list$parentId == "parent") head(kids, limit) else list()
		}
	)
	
	files <- suppressMessages(
		item_list_files(new_item("parent"), recursive = TRUE)
	)
	
	expect_equal(files$fname, paste0(1:25, ".csv"))
})


test_that("recursive file list works right", {
	skip_on_cran()
	
	if(!sb_ping()) skip("sciencebase unavailable, tests won't work")
	
	sb_id <- "59cadcffe4b017cf314095a7"
	
	item <- item_get(sb_id)
	
	files <- item_list_files(item, recursive = TRUE)
	
	expect_true(nrow(files) > 100)
})

test_that("cloud facets", {
	
	skip_on_cran()
	
	if(!sb_ping()) skip("sciencebase unavailable, tests won't work")
	
	sbid <- "69330512d4be02765ea81805"
	
	item <- item_get(sbid)
	
	files <- item_list_files(sbid)
	
	# verify that a cloud shapefile is in here
	expect_true(any(sapply(attr(files, "cloud"), \(x) x$cuid != "" & grepl("shp", x$key))))
	
})