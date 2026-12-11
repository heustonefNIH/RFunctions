# Notes ---------------------------------------------------------

# Changing this to a sourced file. Everything is pretty much plug and play

# Unintegrated plots ----------------------------------------------------------
unintegrated.plots <- function(
		seurat.object = seurat.object, 
		cols = color.palette, 
		compare.by = NULL, 
		suffix = NULL, 
		mk_dir = "pngs" #NULL, or name of folder
)
{
	print("Making pictures!")
	
	named.color.palette <- color.palette[1:length(levels(seurat.object@active.ident))]
	names(named.color.palette) <- levels(seurat.object@active.ident)
	if(!any(nzchar(suffix) || is.null(suffix))){
		suffix = paste0("-", suffix)
	}
	if(!is.null(mk_dir)){
		if (!dir.exists(file.path(mk_dir))) {
			dir.create(file.path(mk_dir), recursive = TRUE)
		}
	}
	
	# Pre integration plots ---------------------------------------------------
	if(!is.null(compare.by)){
		if(is.list(compare.by)){
			message("compare.by is not a list. Skipping")
			next
			lapply(names(compare.by), function(metadata.column) {
				comparison <- compare.by[[metadata.column]]
				compare.suffix <- paste0("-", comparison[1], suffix)
				tryCatch({
					p1 <- DimPlot(
						seurat.object, 
						reduction = "pca", 
						cols = color.palette, 
						shuffle = T, 
						label = T, 
						label.size = 7, 
						repel = T, 
						group.by = metadata.column) + 
						transparent.theme
					plot(p1)
					
					ggplot2::ggsave(
						filename = file.path(mk_dir, paste0(rnaProject, "-pca-unintegrated-", compare.suffix, ".png")), 
						plot = p1, 
						limitsize = FALSE, 
						bg = "transparent"
					)}, error = function(e){
						message("Error in plot: ", e$message)
					})
				tryCatch({
					col.count <- ceiling(
						sqrt(
							length(
								levels(
									seurat.object@meta.data[["unintegrated_clusters"]]
								)
							)
						)
					)
					p1 <- DimPlot(
						seurat.object, 
						reduction = "pca", 
						cols = color.palette, 
						shuffle = T, 
						label = F, 
						group.by = metadata.column, 
						split.by = "unintegrated_clusters", 
						ncol = col.count) + 
						transparent.theme
					plot(p1)
					ggplot2::ggsave(
						filename = file.path(mk_dir, paste0(rnaProject, "-pca-unintegrated-by_", compare.suffix, "Cluster.png")), 
						plot = p1, 
						limitsize = FALSE, 
						bg = "transparent"
					)
				}, error = function(e){
					message("Error in plot: ", e$message)
				})
			}
			)
		} else {
			compare.suffix <- paste0("-", compare.by)
			tryCatch({
				p1 <- DimPlot(
					seurat.object, 
					reduction = "pca", 
					cols = color.palette, 
					shuffle = T, 
					label = T, 
					label.size = 7, 
					repel = T, 
					group.by = compare.by) + 
					transparent.theme
				plot(p1)
				
				ggplot2::ggsave(
					filename = file.path(mk_dir, paste0(rnaProject, "-pca-unintegrated", compare.suffix, ".png")), 
					plot = p1, 
					limitsize = FALSE, 
					bg = "transparent"
				)}, error = function(e){
					message("Error in plot: ", e$message)
				})
			tryCatch({
				col.count <- ceiling(
					sqrt(
						length(
							levels(
								seurat.object@meta.data[["unintegrated_clusters"]]
							)
						)
					)
				)
				p1 <- DimPlot(
					seurat.object, 
					reduction = "pca", 
					cols = color.palette, 
					shuffle = T, 
					label = F, 
					group.by = compare.by, 
					split.by = "unintegrated_clusters", 
					ncol = col.count) + 
					transparent.theme
				plot(p1)
				ggplot2::ggsave(
					filename = file.path(mk_dir, paste0(rnaProject, "-pca-unintegrated-", compare.suffix, "-byCluster.png")), 
					plot = p1, 
					limitsize = FALSE, 
					bg = "transparent"
				)
			}, error = function(e){
				message("Error in plot: ", e$message)
			})
		}
	}
	
	# Elbow plot --------------------------------------------------------------
	
	tryCatch({
		#elbowplot
		p1 <- ElbowPlot(seurat.object, ndims = 30) +
			transparent.theme
		
		ggplot2::ggsave(
			filename = file.path(paste0("pngs/", rnaProject, "-pca-elbowPlot-unintegrated", suffix, ".png")), 
			plot = p1,
			limitsize = FALSE, 
			bg = "transparent"
		)
	}, error = function(e){
		message("Error in plot: ", e$message)
	})
	
	
	# VizDimLoadings ----------------------------------------------------------
	
	tryCatch({
		p1 <- VizDimLoadings(seurat.object, 
												 dims = 1:10, 
												 reduction = "pca", 
												 ncol = 5)
		plot(p1)
		ggplot2::ggsave(
			filename = file.path(mk_dir, paste0(rnaProject, "-vizDimLoadings.png")), 
			plot = p1, 
			limitsize = FALSE, 
			bg = "transparent"
		)}, error = function(e){
			message("Error in plot: ", e$message)
		})
	
	# Plotting unintegrated UMAPS ---------------------------------------------
	
	tryCatch({
		p1 <- DimPlot(
			seurat.object, 
			reduction = "umap.unintegrated", 
			cols = color.palette, 
			shuffle = T, 
			label = F, 
			label.size = 7, 
			repel = T, 
			group.by = "orig.ident") + 
			transparent.theme
		plot(p1)
		ggplot2::ggsave(
			filename = file.path(mk_dir, paste0(rnaProject, "-umaps-unintegrated-origIdent.png")),			
			plot = p1, 
			limitsize = FALSE, 
			bg = "transparent",
		)
	}, error = function(e){
		message("Error in plot: ", e$message)
	})
	
	tryCatch({
		p1 <- DimPlot(
			seurat.object, 
			reduction = "umap.unintegrated", 
			cols = color.palette, 
			shuffle = T, 
			label = F, 
			label.size = 7, 
			repel = T, 
			group.by = "unintegrated_clusters") + 
			transparent.theme
		plot(p1)
		png(filename = file.path(mk_dir, paste0(rnaProject, "-umaps-unintegrated-clust.png")), 
				height = 1000, width = 1200)
		plot(p1)
		dev.off()
	}, error = function(e){
		message("Error in plot: ", e$message)
	})
}

# Integrated plots ----------------------------------------------------------

integrated.plots <- function(
		seurat.object = seurat.object, 
		cols = color.palette, 
		compare.by = NULL, 
		suffix = NULL,
		mk_dir = "pngs" #NULL, or name of folder
		
)
{
	print("Making pictures!")
	
	named.color.palette <- color.palette[1:length(levels(seurat.object@active.ident))]
	names(named.color.palette) <- levels(seurat.object@active.ident)
	
	if(!any(nzchar(suffix) || is.null(suffix))){
		suffix = paste0("-", suffix)
	} else {
		suffix = ""
	}
	if(!is.null(mk_dir)){
		if (!dir.exists(file.path(mk_dir))) {
			dir.create(file.path(mk_dir), recursive = TRUE)
		}
	}
	
	# Plot integrated UMAPs -----------------------------------------------------
	message("umaps with compare.by")
	if(!is.null(compare.by)){
		if(is.list(compare.by)){
			lapply(names(compare.by), function(metadata.column){
				comparison <- compare.by[[metadata.column]]
				compare.suffix <- paste0(comparison[1], suffix)
				tryCatch({
					col.count <- ceiling(
						sqrt(
							length(
								levels(
									seurat.object@meta.data[["rpca_clusters"]]
								)
							)
						)
					)
					p1 <- DimPlot(
						seurat.object, 
						reduction = "rpca", 
						cols = color.palette, 
						shuffle = T, 
						label = F, 
						group.by = metadata.column, 
						split.by = "rpca_clusters", 
						ncol = col.count) + 
						transparent.theme
					plot(p1)
					ggplot2::ggsave(
						filename = file.path(mk_dir, paste0(rnaProject, "-rpca-", compare.suffix, "-by_rc.png")), 
						plot = p1, 
						limitsize = FALSE, 
						bg = "transparent"
					)}, error = function(e){
						message("Error in plot: ", e$message)
					})
				
				tryCatch({
					p1 <- DimPlot(
						seurat.object, 
						reduction = "umap.rpca", 
						cols = color.palette, 
						shuffle = T, 
						label = F, 
						label.size = 7, 
						repel = T, 
						group.by = metadata.column) + 
						transparent.theme
					plot(p1)
					ggplot2::ggsave(
						filename = file.path(mk_dir, paste0(rnaProject, "-umaps-", compare.suffix, ".png")), 
						plot = p1, 
						limitsize = FALSE, 
						bg = "transparent"
					)		}, error = function(e){
						message("Error in plot: ", e$message)
					})
			}
			)
		} else {
			compare.suffix <- paste0("-", compare.by)
			tryCatch({
				col.count <- ceiling(
					sqrt(
						length(
							levels(
								seurat.object@meta.data[["rpca_clusters"]]
							)
						)
					)
				)
				p1 <- DimPlot(
					seurat.object, 
					reduction = "rpca", 
					cols = color.palette, 
					shuffle = T, 
					label = F, 
					group.by = compare.by, 
					split.by = "rpca_clusters", 
					ncol = col.count) + 
					transparent.theme
				plot(p1)
				ggplot2::ggsave(
					filename = file.path(mk_dir, paste0(rnaProject, "-rpca-", compare.suffix, "-by_rc.png")), 
					plot = p1, 
					limitsize = FALSE, 
					bg = "transparent"
				)}, error = function(e){
					message("Error in plot: ", e$message)
				})
			
			tryCatch({
				p1 <- DimPlot(
					seurat.object, 
					reduction = "umap.rpca", 
					cols = color.palette, 
					shuffle = T, 
					label = F, 
					label.size = 7, 
					repel = T, 
					group.by = compare.by) + 
					transparent.theme
				plot(p1)
				ggplot2::ggsave(
					filename = file.path(mk_dir, paste0(rnaProject, "-umaps-", compare.suffix, ".png")), 
					plot = p1, 
					limitsize = FALSE, 
					bg = "transparent"
				)		}, error = function(e){
					message("Error in plot: ", e$message)
				})
			
		}
		# plots without `compare.by` flag -----------------------------------------
		message("plots without compare.by")
		tryCatch({
			p1 <- DimPlot(
				seurat.object, 
				reduction = "umap.rpca", 
				cols = color.palette, 
				shuffle = T, 
				label = F, 
				label.size = 7, 
				repel = T, 
				group.by = "orig.ident") + 
				transparent.theme
			plot(p1)
			ggplot2::ggsave(
				filename = file.path(mk_dir, paste0(rnaProject, "-umap-origIdent", suffix, ".png")), 
				plot = p1, 
				units = "px", 
				limitsize = FALSE, 
				bg = "transparent"
			)}, error = function(e){
				message("Error in plot: ", e$message)
			})
		
		tryCatch({
			p1 <- DimPlot(
				seurat.object, 
				reduction = "umap.rpca", 
				cols = color.palette, 
				shuffle = T, 
				label = F, 
				label.size = 7, 
				repel = T, 
				group.by = "orig.ident", 
				split.by = "orig.ident") + 
				transparent.theme
			plot(p1)
			ggplot2::ggsave(
				filename = file.path(mk_dir, paste0(rnaProject, "-umap-byorigIdent.png")), 
				plot = p1, 
				units = "px", 
				limitsize = FALSE, 
				bg = "transparent"
			)}, error = function(e){
				message("Error in plot: ", e$message)
			})
		
		tryCatch({
			p1 <- DimPlot(
				seurat.object, 
				reduction = "umap.rpca", 
				cols = color.palette, 
				shuffle = T, 
				label = F, 
				label.size = 7, 
				repel = T, 
				group.by = "rpca_clusters") + 
				transparent.theme
			plot(p1)
			ggplot2::ggsave(
				filename = file.path(mk_dir, paste0(rnaProject, "-umaps-rc", suffix, ".png")), 
				plot = p1, 
				limitsize = FALSE, 
				bg = "transparent"
			)	}, error = function(e){
				message("Error in plot: ", e$message)
			})
		
		tryCatch({
			p1 <- DimPlot(
				seurat.object, 
				reduction = "umap.rpca", 
				cols = color.palette, 
				shuffle = T, 
				label = T, 
				label.size = 7, 
				repel = T, 
				group.by = "rpca_clusters") + 
				transparent.theme
			plot(p1)
			ggplot2::ggsave(
				filename = file.path(mk_dir, paste0(rnaProject, "-umaps-rc", suffix, "-lbl.png")), 
				plot = p1, 
				limitsize = FALSE, 
				bg = "transparent"
			)}, error = function(e){
				message("Error in plot: ", e$message)
			})
		
		
		# Visualization -----------------------------------------------------------
		
		message("vln plots")
		tryCatch({
			p1 <- VlnPlot(seurat.object,
										features = c(
											"nCount_RNA", "nFeature_RNA", "percent.mt", 
											"percent.ribo", doublet_score, "percent.hb"),
										group.by = "rpca_clusters", 
										pt.size = 0, 
										cols = color.palette, 
										ncol = 3)
			plot(p1)
			ggplot2::ggsave(
				filename = file.path(mk_dir, paste0(rnaProject, "-vln-qc_by_clust", suffix, ".png")),
				plot = p1, 
				limitsize = FALSE, 
				bg = "transparent"
			)}, error = function(e){
				message("Error in plot: ", e$message)
			})
		
		
		# ClusterQC plots --------------------------------------------------------
		message("cluster qc plots")
		tryCatch({
			
			pct.table <- seurat.object@meta.data %>%
				dplyr::count(orig.ident, rpca_clusters, name = "pct_cells") %>%
				group_by(rpca_clusters) %>%
				mutate(prop = pct_cells / sum(pct_cells)*100) %>%
				ungroup()
			
			p1 <- ggplot(pct.table, aes(x = orig.ident, y = prop, group = orig.ident, fill = orig.ident)) +
				geom_col(position = "dodge") + 
				facet_wrap(~rpca_clusters) +
				geom_hline(yintercept = 75) +
				theme_bw() + 
				theme(axis.text.x = element_text(angle = 90, hjust = 1))
			plot(p1)
			
			png(filename = file.path(mk_dir, paste0(rnaProject, "-bar-pct.ident_per_cluster", suffix, ".png")), 
					height = 1000, width = 1000)
			plot(p1)
			dev.off()
		}, error = function(e){
			message("Error in plot: ", e$message)
		})
		
		
		
		
		# Cluster tree plots ------------------------------------------------------
		message("cluster tree plots")
		tryCatch({
			data.tree <- Tool(object = seurat.object, slot = "BuildClusterTree")
			ape::plot.phylo(x = data.tree, direction = "downwards")
			
			png(filename = file.path(mk_dir, paste0(rnaProject, "-clusterTree", suffix, ".png")), 
					height = 1200, width = 1000)
			ape::plot.phylo(x = data.tree, direction = "downwards")
			dev.off()
			rm(data.tree)
		}, error = function(e){
			message("Error in plot: ", e$message)
		})
	}
	
}
# Distribution plots ------------------------------------------------------
distribution.plots <- function(
		seurat.object = seurat.object, 
		cols = color.palette, 
		compare.by = NULL, 
		suffix = NULL,
		mk_dir = "pngs" #NULL, or name of folder
		
)
{
	print("Making pictures!")
	
	named.color.palette <- color.palette[1:length(levels(seurat.object@active.ident))]
	names(named.color.palette) <- levels(seurat.object@active.ident)
	
	if(nzchar(suffix) || is.null(suffix)){
		suffix = paste0("-", suffix)
	} else {
		suffix = ""
	}
	if(!is.null(mk_dir)){
		if (!dir.exists(file.path(mk_dir))) {
			dir.create(file.path(mk_dir), recursive = TRUE)
		}
	}
	
	message("distribution plots")
	
	tryCatch({
		if(is.list(compare.by)){
			donor_cluster_props <- seurat.object@meta.data %>%
				dplyr::count(DonorID, !!sym(compare.by), rpca_clusters, name = "n_cells") %>%
				group_by(DonorID) %>%
				mutate(prop = n_cells / sum(n_cells)) %>%
				ungroup()
			
			p1 <-	ggplot2::ggplot(donor_cluster_props,
														aes(x = .data[[compare.by]], y = prop, group = DonorID, colour = DonorID)) +
				geom_point(size = 3) +
				scale_color_manual(values = color.palette) + 
				facet_wrap(~ rpca_clusters, scales = "free_y") +
				theme_bw()
			plot(p1)
			ggplot2::ggsave(
				filename = file.path(mk_dir, paste0(rnaProject, "-cellProp_per_origIdent", suffix, ".png")), 
				plot = p1, 
				limitsize = FALSE, 
				bg = "transparent"
			)}
	}, error = function(e){
		message("Error in plot: ", e$message)
	})
}	

# cell.type.plots --------------------------------------------

cell.type.plots <- function(
		seurat.object = seurat.object, 
		cols = color.palette, 
		anno.col = groupby.col,
		scr.col = scoreby.col,
		compare.by = NULL, 
		suffix = NULL, 
		mk_dir = "pngs",
		feature.threshold = 0
)
{
	print("Making pictures!")
	
	named.color.palette <- color.palette[1:length(levels(seurat.object@active.ident))]
	names(named.color.palette) <- levels(seurat.object@active.ident)
	if(nzchar(suffix) || is.null(suffix)){
		suffix = paste0("-", suffix)
	}
	if(!is.null(mk_dir)){
		if (!dir.exists(file.path(mk_dir))) {
			dir.create(file.path(mk_dir), recursive = TRUE)
		}
	}
	tryCatch({
		p1 <- DimPlot(
			seurat.object,
			reduction = "umap.rpca",
			cols = cols,
			shuffle = T,
			label = F,
			label.size = 7,
			repel = T,
			group.by = anno.col) +
			transparent.theme
		plot(p1)
		ggplot2::ggsave(
			filename = file.path(mk_dir, paste0(rnaProject, "-umap-ct", suffix, ".png")),
			limitsize = FALSE, 
			bg = "transparent"
		)	}, error = function(e){
			message("Error in plot: ", e$message)
		})
	
	tryCatch({
		p1 <- DimPlot(
			seurat.object,
			reduction = "umap.rpca",
			cols = cols,
			shuffle = T,
			label = T,
			label.size = 7,
			repel = T,
			group.by = anno.col) +
			transparent.theme
		plot(p1)
		ggplot2::ggsave(
			filename = file.path(mk_dir, paste0(rnaProject, "-umap-ct", suffix, "-lbl.png")),
			limitsize = FALSE, 
			bg = "transparent"
		)	}, error = function(e){
			message("Error in plot: ", e$message)
		})
	
	tryCatch({
		p1 <- DimPlot(
			seurat.object,
			reduction = "umap.rpca",
			cols = cols,
			shuffle = T,
			label = F,
			label.size = 7,
			repel = T,
			group.by = anno.col,
			split.by = "rpca_clusters",
			ncol = ceiling(sqrt(length(unique(seurat.object[[anno.col]])))) + 1) +
			transparent.theme
		plot(p1)
		ggplot2::ggsave(
			filename = file.path(mk_dir, paste0(rnaProject, "-umap-pred.id_byrc", suffix, ".png")),
			limitsize = FALSE, 
			bg = "transparent"
		)}, error = function(e){
			message("Error in plot: ", e$message)
		})
	
	tryCatch({
		p1 <- FeaturePlot(
			seurat.object,
			features = scr.col, 
			reduction = "umap.rpca", 
			min.cutoff = feature.threshold) +
			transparent.theme
		plot(p1)
		ggplot2::ggsave(
			filename = file.path(mk_dir, paste0(rnaProject, "-featplot-pred.scr", suffix, ".png")),
			limitsize = FALSE, 
			bg = "transparent"
		)}, error = function(e){
			message("Error in plot: ", e$message)
		})
	tryCatch({
		p1 <- VlnPlot(
			seurat.object,
			features = scr.col, 
			pt.size = 0,
			cols = cols) +
			transparent.theme
		plot(p1)
		ggplot2::ggsave(
			filename = file.path(mk_dir, paste0(rnaProject, "-vln-pred.scr", suffix, ".png")),
			limitsize = FALSE, 
			bg = "transparent"
		)}, error = function(e){
			message("Error in plot: ", e$message)
		})
}



# Highlight plots ---------------------------------------------------------


highlight.idents.plots <- function(
		seurat.object = seurat.object, 
		cols.highlight = c('#DE2D26', 'grey50'), 
		highlight.category = "rpca_clusters", 
		suffix = NULL, 
		mk_dir = "pngs/highlight" #NULL, or name of folder
){
	print("Making pictures!")
	
	named.color.palette <- color.palette[1:length(levels(seurat.object@active.ident))]
	names(named.color.palette) <- levels(seurat.object@active.ident)
	
	if(nzchar(suffix) || is.null(suffix)){
		suffix = paste0("-", suffix)
	} else {
		suffix = ""
	}
	if(!is.null(mk_dir)){
		if (!dir.exists(file.path(mk_dir))) {
			dir.create(file.path(mk_dir), recursive = TRUE)
		}
	}
	if(!highlight.category %in% colnames(seurat.object@meta.data)){
		stop("highlight.category must match a metadata col ID")
	}
	
	tryCatch({
		so <- seurat.object
		Idents(so) <-  highlight.category
		if(!is.null(levels(Idents(so)))){
			ident.list <- levels(Idents(so))
		} else {
			ident.list <- unique(Idents(so))
		}
		for(i in ident.list){
			plot.title <- paste(highlight.category, "-", i)
			p1 <- DimPlot(
				so, 
				reduction = "umap.rpca", 
				cols.highlight = cols.highlight,
				cells.highlight = WhichCells(
					so, 
					idents = i
				) 
			) +
				NoAxes() + 
				NoLegend() + 
				ggtitle(plot.title)
			plot(p1)
			ggplot2::ggsave(
				filename = file.path(mk_dir, paste0(rnaProject, "-umap", suffix, "_", i, ".png")), 
				plot = p1, 
				limitsize = FALSE, 
				bg = "transparent"
			)
		}
	}, error = function(e){
		message("Error in plot: ", e$message)
	})
}	


